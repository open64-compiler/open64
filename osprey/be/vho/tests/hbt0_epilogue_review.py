"""Execute the actual packed/scalar BF16 store branches with completed values.

Only packed PTX conversion/store operations are replaced by a host oracle.
Actual guard, addresses and scalar conversions stay intact. No GPU arithmetic,
race, or opaque descriptor validity is inferred. Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
"""
from pathlib import Path
import argparse
import json
import re
import subprocess
from ai_matmul_cuda.wgmma_report import ASM


def expressions(text):
    """Preserve original balanced operand expressions instead of rebuilding addresses."""
    result=[];cursor=0
    while cursor<len(text):
        match=re.search(r'"[lf]"\s*\(',text[cursor:])
        if not match:break
        start=cursor+match.end();depth=1;end=start
        while depth:
            if text[end]=='(':depth+=1
            if text[end]==')':depth-=1
            end+=1
        result.append(text[start:end-1]);cursor=end
    return result


def closing(text,opening):
    """Find a body boundary while ignoring braces inside emitted assembly strings."""
    clean=re.sub(r'"(?:[^"\\]|\\.)*"',lambda m:' '*len(m[0]),text);depth=1;i=opening+1
    while depth:
        if clean[i]=='{':depth+=1
        if clean[i]=='}':depth-=1
        i+=1
    return i


prefix=r'''
// Host-only execution of selected BF16 epilogue addresses and alignment guards.
// Owner: HBT0 test adapter. Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cstdint>
typedef unsigned short _UINT16;
typedef unsigned int _UINT32;
typedef unsigned long long _UINT64;
typedef long long _INT64;
typedef float _IEEE32;
struct HBT0_DIM { unsigned x,y,z; };
static HBT0_DIM blockIdx;
static unsigned packed_calls;
/* Preserve emitted bitcasts without numeric conversion. */
static unsigned __float_as_uint(float value) { unsigned bits; std::memcpy(&bits,&value,4); return bits; }
/* Independent tie/remainder oracle; NaNs retain the high payload and quiet bit. */
static unsigned short reference_bits(float value) {
    unsigned bits=__float_as_uint(value), high=bits>>16, remainder=bits&65535;
    if ((bits&0x7fffffff)>0x7f800000) return high|64;
    return high+(remainder>32768 || (remainder==32768 && (high&1)));
}
/* Supply completed fragment values with ties, signed zero, infinities and NaNs. */
static float sample_value(unsigned row,unsigned column) {
    const unsigned raw[]={0,0x80000000,0x3f800000,0x3f808000,0x3f818000,0xbf818000,
       0x00008000,0x00018000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
       0x7fc12345,0xffc12345,0x7f812345,0xff812345};
    unsigned bits=raw[(row*17+column*7)%16];float result;std::memcpy(&result,&bits,4);return result;
}
/* Model only one completed packed store; actual operands/guard remain emitted code. */
static void HBT0_host_pack(unsigned long long address,float low,float high) {
    unsigned short values[]={reference_bits(low),reference_bits(high)};
    std::memcpy(reinterpret_cast<void *>(address),values,4);++packed_calls;
}
/* Exercise the actual selected epilogue after the explicitly modeled completed atom. */
static void run_epilogue(unsigned short *c,unsigned tid) {
    long long mma_tid=tid;unsigned raw_bits;
'''
suffix=r'''
}
/* Check every dense output and both surrounding canaries under both alignments. */
int main(int argc,char **argv) {
    if(argc!=2)return 2;unsigned offset=std::strtoul(argv[1],NULL,10);if(offset!=0&&offset!=2)return 3;
    void *base=NULL;if(posix_memalign(&base,256,1024*1024*2+256))return 4;
    std::memset(base,0xa5,1024*1024*2+256);unsigned char *start=static_cast<unsigned char *>(base)+16+offset;
    unsigned short *c=reinterpret_cast<unsigned short *>(start);
    for(unsigned by=0;by<16;++by)for(unsigned bx=0;bx<16;++bx)for(unsigned tid=0;tid<128;++tid) {
        blockIdx={bx,by,0};run_epilogue(c,tid);
    }
    for(unsigned row=0;row<1024;++row)for(unsigned column=0;column<1024;++column)
        if(c[row*1024+column]!=reference_bits(sample_value(row,column)))return 5;
    unsigned char *raw=static_cast<unsigned char *>(base);
    for(unsigned i=0;i<16+offset;++i)if(raw[i]!=0xa5)return 6;
    for(unsigned i=16+offset+1024*1024*2;i<1024*1024*2+256;++i)if(raw[i]!=0xa5)return 7;
    if(packed_calls!=(offset==0?1024*1024/2:0))return 8;
    std::printf("alignment=%u outputs=1048576 packed_stores=%u canaries=passed GPU=unverified\n",offset?2:4,packed_calls);
    free(base);return 0;
}
'''
def main():
    """Compile selected epilogue fixtures into a fresh directory and retain all results."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--recipes', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    root, out = args.recipes, args.output
    out.mkdir(parents=True, exist_ok=False)
    results=[]
    for name in ['15','22','23','24']:
        source=(root/name/'selected.cu').read_text();begin=source.index('if(((_UINT64)(c) & 3ULL) == 0ULL)');first=closing(source,source.index('{',begin));second=source.index('{',first);end=closing(source,second);body=source[begin:end]
        matches=list(ASM.finditer(body))
        if len(matches)!=16:raise ValueError('unexpected packed epilogue shape')
        for match in reversed(matches):
            if 'st.global.b32' not in match[1]:raise ValueError('unexpected operation')
            args=expressions(match[2])
            if len(args)!=3:raise ValueError('packed operand ABI differs')
            body=body[:match.start()]+'HBT0_host_pack('+','.join(args)+')'+body[match.end():]
        locals=''
        for reg in range(32):
            locals+=f'float mma_acc_{reg}=sample_value(blockIdx.y*64+(tid/32)*16+(tid%32)/4+{((reg>>1)&1)*8},blockIdx.x*64+(tid%4)*2+{(reg>>2)*8+(reg&1)});\n'
        path=out/(name+'.cxx');path.write_text(prefix+locals+body+suffix)
        for opt in [0,3]:
            exe=out/(name+'-o'+str(opt));cmd=['g++','-std=c++11','-O'+str(opt),'-fno-fast-math','-ffp-contract=off',str(path),'-o',str(exe)]
            p=subprocess.run(cmd,stdout=subprocess.PIPE,stderr=subprocess.STDOUT);(out/(exe.name+'.build.log')).write_bytes(p.stdout)
            if p.returncode:raise RuntimeError(exe.name)
            for offset in [0,2]:
                p=subprocess.run([str(exe),str(offset)],stdout=subprocess.PIPE,stderr=subprocess.STDOUT);(out/(exe.name+'-align'+str(offset)+'.log')).write_bytes(p.stdout)
                if p.returncode:raise RuntimeError(exe.name+' '+str(p.returncode))
                results.append(dict(case=name,optimization=opt,alignment=4 if not offset else 2,result=p.stdout.decode().strip()))
    # A deliberately wrong runtime alignment guard must not pass this host oracle.
    mutant=out/'wrong-alignment.cxx';mutant.write_text((out/'15.cxx').read_text().replace('& 3ULL) == 0ULL','& 3ULL) == 2ULL',1));exe=out/'wrong-alignment'
    subprocess.run(['g++','-std=c++11','-O2',str(mutant),'-o',str(exe)],check=True)
    p=subprocess.run([str(exe),'2'],stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
    if not p.returncode:raise RuntimeError('alignment mutation accepted')
    (out/'report.json').write_text(json.dumps(dict(results=results,alignment_mutation_rejected=p.returncode,gpu_execution='not_run'),indent=2)+'\n');print('16 selected-epilogue runs passed; bad guard rejected')


if __name__ == '__main__':
    main()
