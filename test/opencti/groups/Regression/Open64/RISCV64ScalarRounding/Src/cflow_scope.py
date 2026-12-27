"""Verify the shared CFLOW phase boundary and mandatory branch emission."""
import os
from pathlib import Path
import re
import shlex
import shutil

from check import assemble, compile_open64, flags, llvm_tool, run


def assert_cflow_trace(path, expected):
    """Use the native CFLOW trace to detect an executed optional pass."""
    trace = path.read_text()
    assert bool(re.search(r"CFLOW \([^\n]+\) -- before optimization", trace)) == expected


def check_cflow_scope(folder, spec):
    """Run O0/O1 with CFLOW explicitly enabled, execute far branches, and
    show that the same shared entry is available at O2 on a small PU.
    """
    abi = spec["abi"]
    options = ["-CG:cflow=on", "-Wb,-tt47:1"]
    for opt in ("-O0", "-O1"):
        case_dir = folder / opt[1:]
        case_dir.mkdir()
        source = Path(shutil.copyfile("cflow-scope.c", case_dir / "cflow-scope.c"))
        shutil.copyfile("cflow-scope-peer.c", case_dir / "cflow-scope-peer.c")
        asm, _ = compile_open64(case_dir, source, abi, extra_flags=options, optimization=opt)
        assert_cflow_trace(case_dir / "cflow-scope.cg.t", False)
        # A B-type displacement cannot reach across all 512 volatile updates.
        assert re.search(r"(?m)^\s*jal (?:x0|zero),", asm), "missing mandatory long jump"
        gcc = os.environ["OPEN64_RV64_GCC14"]
        gcc_flags = flags(abi, optimization=opt) + ["-fno-pic", "-fno-pie", "-msmall-data-limit=0", "-fno-stack-protector", "-fno-inline"]
        run(case_dir, "gcc", [gcc, *gcc_flags, "-S", source, "-o", "gcc.s"])
        run(case_dir, "caller", [gcc, *gcc_flags, "-S", "cflow-scope-peer.c", "-o", "caller.s"])
        assemble(case_dir, "gcc", abi)
        assemble(case_dir, "caller", abi)
        for label in ("open64", "gcc"):
            run(case_dir, label + "-link", [llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static", "-e", "_start", "-o", label + ".elf", "caller.o", label + ".o"])
            run(case_dir, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])

    # Reuse the ordinary driver-produced WHIRL to exercise only the CG phase
    # at O2. This does not enable or certify the O2 WHIRL optimizer.
    control = folder / "positive-input"
    control.mkdir()
    source = Path(shutil.copyfile("cflow-positive.c", control / "cflow-positive.c"))
    compile_open64(control, source, abi, extra_flags=options, optimization="-O1")
    command, = [shlex.split(line) for line in (control / "open64.stderr").read_text().splitlines()
                if line.split() and line.split()[0].endswith("/be")]
    assert "-O1" in command and any("-PHASE:" in part and "w=off" in part for part in command)
    for name, opt, cgopt, expected in (("O2", "-O2", None, True),
                                      ("O1-cg-override", "-O1", "-CG:opt_level=2", False)):
        run_dir = folder / name
        run_dir.mkdir()
        shutil.copyfile(control / "cflow-positive.B", run_dir / "cflow-positive.B")
        args = [opt if arg == "-O1" else arg for arg in command]
        if cgopt:
            args.append(cgopt)
        run(run_dir, "backend", args)
        trace = run_dir / "cflow-positive.t"
        assert_cflow_trace(trace, expected)
        trace.rename(run_dir / "cflow-positive.cg.t")
        assemble(run_dir, "open64", abi)
        run(run_dir, "whirl", [os.environ["OPEN64_RV64_IR_B2A"], "-st", "-src", "cflow-positive.B", "cflow-positive.T"])
