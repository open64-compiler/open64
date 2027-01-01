#!/usr/bin/env python3
"""Verify actual DRR2 driver forwarding and emitted native/legacy boundaries.

FX images traverse post-LNO; existing callable producers stop at the frontend
with -fe. Generic lowering of their unconverted formal/result handles remains a
separate DRR3 gate. Design: doc/AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md.
"""
import argparse
from pathlib import Path
import datetime,hashlib,json,os,re,shutil,subprocess,time


def main():
    """Require fresh outputs and prove the requested mode in actual WHIRL."""
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('output',type=Path)
    parser.add_argument('--build-root',type=Path,required=True)
    args=parser.parse_args()
    out=args.output.resolve();out.mkdir()
    build=args.build_root.resolve()/'osprey/targdir';commands=[];results={}
    def run(label,command,cwd=None,env=None,refusal=False):
        """Retain complete process output, commands, selected environment and status."""
        command=list(map(str,command));tick=time.monotonic()
        started=datetime.datetime.now(datetime.timezone.utc).isoformat()
        p=subprocess.run(command,cwd=cwd,env=env,stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
        (out/(label+'.log')).write_bytes(p.stdout)
        commands.append(dict(label=label,command=command,cwd=str(cwd),started=started,
            elapsed_seconds=time.monotonic()-tick,exit_status=p.returncode,
            environment={k:(env or os.environ).get(k) for k in ('LD_LIBRARY_PATH','LD_DEBUG','PYTHONPATH')}))
        (out/'commands.json').write_text(json.dumps(commands,indent=2)+'\n')
        assert (p.returncode!=0 if refusal else p.returncode==0),(label,p.stdout.decode(errors='replace')[-1000:])
        return p.stdout.decode(errors='replace')
    env=os.environ.copy();env['LD_LIBRARY_PATH']=':'.join(str(build/p) for p in ('be','wopt','ipl','lno'))
    env['LD_DEBUG']='libs';env['PYTHONDONTWRITEBYTECODE']='1'
    env['PYTHONPATH']=str(build/'torch2whirl/python')
    for family,filename in [('FX','drr2_cnn.py'),('callable','secure_resnet20.py')]:
        source=Path(__file__).with_name('models')/filename
        for level in range(4):
            for mode in ('legacy','native'):
                key=f'{family}-O{level}-{mode}';directory=out/key;directory.mkdir()
                text=run(key,[build/'driver/openpy','-run-build='+str(args.build_root.resolve()),'-show','-keep',f'-O{level}','-c',
                    *(['-fe'] if family=='callable' else ['-PHASE:l=on:w=off:c=off']),f'-Wf,--backend,native,--cnn-region-mode,{mode}'+(',--multiple-pu' if family=='callable' else ''),source],directory,env)
                assert '--cnn-region-mode '+mode in text, (key,'construction mode was not forwarded')
                if family=='callable':
                    assert '--multiple-pu' in text, (key,'PU mode was not forwarded')
                # FX reaches post-LNO; callable capture stops at the supported
                # frontend boundary pending the separate handle-lowering gate.
                loaded=[name for name in ('be.so','wopt.so','ipl.so','lno.so')
                    if any('calling init:' in line and '/'+name in line for line in text.splitlines())]
                assert set(loaded)==({'be.so','wopt.so','ipl.so','lno.so'} if family=='FX' else set()),(key,loaded)
                for stem,suffix in ([('frontend','.B'),('terminal','.N')] if family=='FX' else [('frontend','.B')]):
                    original=directory/(source.stem+suffix);assert original.is_file()
                    image=directory/(stem+'.B');shutil.copy2(original,image)
                    run(key+'-'+stem+'-dump',[build/'ir_tools/ir_b2a','-st','-src',image,image.with_suffix('.T')])
                structure=run(key+'-structure',[build/'ir_tools/dsl_executable_interface_audit',directory/'frontend.B','structure'])
                owners=sum(line.startswith('OWNER ') for line in structure.splitlines())
                calls=sum(line.startswith('CALL ') for line in structure.splitlines())
                bindings=sum(line.startswith('ARGUMENT ') for line in structure.splitlines())
                assert owners==(6 if family=='callable' else 1),(key,owners)
                if family=='callable':assert calls==9 and bindings==129,(key,calls,bindings)
                trace=(directory/'frontend.T').read_text()
                regions=len(re.findall(r'^\s*REGION \d+',trace,re.M))
                assert regions==((5 if family=='callable' else 1) if mode=='legacy' else 0),(key,regions)
                results[key]=dict(loaded=loaded,PU_count=owners,calls=calls,argument_bindings=bindings,regions=regions,frontend_sha256=hashlib.sha256((directory/'frontend.B').read_bytes()).hexdigest(),
                    terminal_sha256=hashlib.sha256((directory/'terminal.B').read_bytes()).hexdigest() if family=='FX' else None)
    for family in ('FX','callable'):
        for mode in ('legacy','native'):
            baseline=(out/(family+'-O0-'+mode)/'frontend.T').read_bytes()
            for level in range(1,4):
                assert baseline==(out/(family+f'-O{level}-'+mode)/'frontend.T').read_bytes(),(family,mode,level)
    foreign=out/'foreign-controls';foreign.mkdir()
    source=Path(__file__).with_name('models')/'drr2_cnn.py'
    image=foreign/'cnn.B'
    run('foreign-controls',[build/'torch2whirl/torch2whirl','-O3','-PHASE:l=on',
        '-include','ignored-foreign-header.h','--backend','native','--cnn-region-mode=native',
        '-o',image,source],foreign,env)
    run('foreign-controls-dump',[build/'ir_tools/ir_b2a','-st','-src',image,image.with_suffix('.T')])
    assert not re.search(r'^\s*REGION \d+',image.with_suffix('.T').read_text(),re.M)
    rejected=foreign/'rejected.B'
    text=run('invalid-owned-control',[build/'torch2whirl/torch2whirl','--cnn-region-mode=invalid',
        '-o',rejected,source],foreign,env,refusal=True)
    assert '--cnn-region-mode requires legacy or native' in text and not rejected.exists()
    (out/'validation.json').write_text(json.dumps(dict(status='passed',vectors=results,
        source_construction_independent_of_optimization_level=True,foreign_controls='ignored including separate operand',invalid_owned_control='refused before publication',
        qualification='eight FX source-to-post-LNO vectors and eight callable frontend-stop vectors; unconverted callable lowering is a separately retained pre-existing DRR3 limitation'),indent=2)+'\n')
    print('DRR2 driver forwarding passed:',len(results),'vectors')


if __name__ == "__main__":
    main()
