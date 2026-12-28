"""Inspect linked transit, cleanup and typed frames, then execute them under QEMU."""
import json
import os
from io import BytesIO
from pathlib import Path
import re
import shutil
import sys

# Reuse the normal scalar driver, LLVM assembly, mapped image and log contracts.
sys.path.insert(0, str(Path(os.environ["OPEN64_RV64_EXTREMA_DIR"]) / "Src"))
from check import compile_open64, llvm_tool, run


def inspect_frames(folder, image):
    """Collect frame bytes and decoded rows after each link and before execution."""
    run(folder, image + "-sections", [llvm_tool("llvm-readelf"), "-SWr", image])
    return run(folder, image + "-frames", [
        llvm_tool("llvm-dwarfdump"), "--eh-frame", image,
    ]).stdout


def check_disabled(folder, level):
    """Keep a second mapped image. Compare code bytes independently of CFI."""
    control = folder / "disabled"
    control.mkdir()
    shutil.copy2(folder / "transit.cc", control / "transit.cc")
    asm, _ = compile_open64(control, control / "transit.cc", "lp64d",
                            extra_flags=["-std=gnu++17", "-Wb,-CG:emit_unwind_directives=off"],
                            optimization=level)
    assert ".cfi_" not in asm
    assert "FDE cie=" not in inspect_frames(control, "open64.o")
    for directory in (folder, control):
        run(directory, "text", [
            llvm_tool("llvm-objcopy"), "--dump-section=.text=text.bin",
            "open64.o", "copy.o",
        ])
    code = (folder / "text.bin").read_bytes()
    assert code and code == (control / "text.bin").read_bytes()


def check_transit(folder, level):
    """Qualify plain frames without a personality and their disabled control."""
    for name in ("transit.cc", "peer.cc"):
        shutil.copy2(name, folder / name)
    asm, whirl = compile_open64(folder, folder / "transit.cc", "lp64d",
                                extra_flags=["-std=gnu++17"], optimization=level)
    assert "foreign" in whirl and "after" in whirl
    assert not re.search(r"__cxa_|_Unwind_|\.cfi_(personality|lsda)", asm)
    assert asm.count(".cfi_startproc") == asm.count(".cfi_endproc") == 7
    assert ".cfi_offset 1," in asm and ".cfi_offset 8," in asm
    assert asm.count(".cfi_remember_state") == asm.count(".cfi_restore_state")
    if level in ("-O2", "-O3"):
        assert ".cfi_offset 20," in asm and ".cfi_offset 53," in asm
    frames = inspect_frames(folder, "open64.o")
    assert "Return address column: 1" in frames
    assert frames.count("FDE cie=") == 7
    assert "DW_CFA_offset: X1 " in frames
    assert "DW_CFA_offset: X8 " in frames

    # Verify the caller slot even when expansion split the address and
    # the last store carries only a low displacement or a zero immediate.
    large = asm.split("_Z5largev:", 1)[1].split(".cfi_endproc", 1)[0]
    sizes = re.findall(r"\.cfi_def_cfa 2, ([0-9]+)", large)
    assert any(int(size) >= 5000 for size in sizes)
    assert ".cfi_offset 1, -" in large and ".cfi_offset 8, -" in large
    check_disabled(folder, level)

    link_and_execute(folder, check_call_rows)


def check_cleanup(folder, level):
    """Require Open64 to own the destructor, call-site table and resume."""
    shutil.copy2("cleanup.cc", folder / "cleanup.cc")
    shutil.copy2("cleanup-peer.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, folder / "cleanup.cc", "lp64d",
                                extra_flags=["-std=gnu++17"], optimization=level)
    assert "VCALL" in whirl and "__Exc_Ptr__" in whirl and "REGION" in whirl
    resumes = [line for line in whirl.splitlines() if "CALL " in line and "_Unwind_Resume" in line]
    assert resumes and all("VCALL " in line for line in resumes)
    assert "__cxa_begin_catch" not in asm and "__cxa_throw" not in asm
    assert asm.count(".cfi_personality") == asm.count(".cfi_lsda") == 2
    assert asm.count("DW.ref.__gxx_personality_v0:") == 1
    assert ".cfi_lsda 0x1b, .range_table._Z7cleanupv" in asm
    assert ".cfi_lsda 0x1b, .range_table._Z3twov" in asm
    assert ".cfi_lsda" not in asm.split("_Z7transitv:", 1)[1].split(".cfi_endproc", 1)[0]
    frames = inspect_frames(folder, "open64.o")
    assert frames.count("LSDA Address:") == 2 and '"zPLR"' in frames
    if level == "-O0":
        # The entry stores are mandatory at every level. At higher levels
        # the unused selector can die and the pointer can use an allocated TN.
        pad = asm.split("Handler.", 1)[1].split("_Unwind_Resume", 1)[0]
        assert re.search(r"sd x10,.*__Exc_Ptr__", pad)
        assert re.search(r"sd x11,.*__Exc_Filter__", pad)
        assert pad.index("__Exc_Ptr__") < pad.index("_ZN5GuardD1Ev") < pad.rindex("__Exc_Ptr__")
    # A protected call with a real pad cannot silently lose its frame.
    # Replay the recorded driver invocation without overwriting the positive.
    negative = folder / "disabled"
    negative.mkdir()
    args = json.loads((folder / "open64.command.json").read_text())["argv"]
    args.insert(1, "-Wb,-CG:emit_unwind_directives=off")
    run(negative, "reject", args, rejection="C++ landing pads require runtime call-frame directives")
    link_and_execute(folder, check_cleanup_rows)


def cleanup_sites(data, pos):
    """Decode the common ULEB call-site ranges from final image bytes."""
    def uleb():
        """Consume exactly one unsigned variable-length value."""
        result = 0
        for shift in range(0, 64, 7):
            raw = stream.read(1)
            if not raw:
                raise AssertionError("truncated ULEB in linked cleanup table")
            byte = raw[0]
            result |= (byte & 127) << shift
            if byte < 128:
                return result
        raise AssertionError("oversized ULEB in linked call-site record")

    # The LPStart is the procedure address. Skip the unused type base and
    # then bound the reader to the call-site area, excluding action bytes.
    stream = BytesIO(data[pos:])
    assert stream.read(1) == bytes([0xff])
    encoding = stream.read(1)
    assert encoding in (b"\xff", b"\x9b")
    if encoding != b"\xff":
        displacement = uleb()
        assert pos + stream.tell() + displacement <= len(data)
    assert stream.read(1) == bytes([1])
    size = uleb()
    records = stream.read(size)
    assert len(records) == size
    stream = BytesIO(records)
    rows = []
    while stream.tell() < size:
        rows.append(tuple(uleb() for _ in range(4)))
    return rows


def linked_frames(dump):
    """Index the final procedure extent, LSDA and CFA rules by linked entry."""
    frames = {}
    for entry in dump.split("FDE cie=")[1:]:
        bounds = re.search(r"pc=([0-9a-fA-F]+)\.+([0-9a-fA-F]+)", entry)
        start, end = (int(field, 16) for field in bounds.groups())
        table = re.search(r"LSDA Address: (?:0x)?([0-9a-fA-F]+)", entry)
        rows = re.findall(r"(?m)^\s*0x([0-9a-f]+): (CFA=.*)$", entry)
        frames[start] = end, int(table[1], 16) if table else None, rows
    return frames


def check_cleanup_rows(dump, assembly, folder, image):
    """Require the protected call and its cleanup row in the same linked PU."""
    sections = (folder / (image + "-sections.stdout")).read_text()
    section = re.search(r"\.except_table\s+PROGBITS\s+(\w+)\s+(\w+)\s+(\w+)", sections)
    base, offset, size = (int(field, 16) for field in section.groups())
    data = (folder / image).read_bytes()[offset:offset + size]
    frames = linked_frames(dump)
    tables = set()
    resumes = [int(pc, 16) for pc in re.findall(
        r"(?m)^\s*([0-9a-f]+):\s+jalr?\s+.*<_Unwind_Resume", assembly)]
    for name in ("_Z7cleanupv", "_Z3twov", "_Z7transitv", "_ZN5GuardD1Ev"):
        start = int(re.search(r"(?m)^([0-9a-f]+) <" + name + r">:", assembly)[1], 16)
        end, table, _ = frames[start]
        if name in ("_Z7transitv", "_ZN5GuardD1Ev"):
            assert table is None, name
            continue
        assert base <= table < base + size and table not in tables
        tables.add(table)
        calls = [int(pc, 16) for pc in re.findall(
            r"(?m)^\s*([0-9a-f]+):\s+jalr?\s+.*<_Z7foreignv>", assembly)
                 if start <= int(pc, 16) < end]
        assert len(calls) == 1, name
        entries = cleanup_sites(data, table - base)
        covered = [(pad, action) for begin, width, pad, action in entries
                   if begin <= calls[0] - start < begin + width]
        assert len(covered) == 1 and covered[0][1] == 0, covered
        landing = start + covered[0][0]
        assert start < landing < end and re.search(r"(?m)^\s*" + format(landing, "x") + ":", assembly)
        assert any(landing <= pc < end for pc in resumes), name
        with (folder / (image + "-pads.txt")).open("a") as report:
            print(name, "call", hex(calls[0]), "LSDA", hex(table),
                  "pad", hex(landing), "action", covered[0][1], file=report)


def link_and_execute(folder, check_rows, link_options=(), modes=("",)):
    """Run every requested observer mode on both linked images.
    Link options affect only this fixture. Never substitute the runtime peer
    for an Open64 throw site, cleanup or boundary.
    """
    root = Path(os.environ["OPEN64_RV64_EH_SYSROOT"]).resolve()
    lib = root / "usr/lib"
    loader = "/lib/ld-musl-riscv64.so.1"
    libraries = [lib / name for name in ("libc++.so.1", "libc++abi.so.1", "libunwind.so.1")]
    for path in libraries + [root / loader[1:]]:
        if not path.is_file():
            raise RuntimeError(f"Missing RV64 scalar EH runtime {path}")
    # The external C++ ABI peer is built separately. The payload has no
    # runtime headers and the link names every input, including the unwinder.
    run(folder, "peer", [
        llvm_tool("clang++"), "--target=riscv64-linux-musl", "-march=rv64gc",
        "-mabi=lp64d", "-O2", "-std=gnu++17", "-fPIC", "-fexceptions", "-nostdinc++",
        "-c", "peer.cc", "-o", "peer.o",
    ])
    for relax in ("relax", "no-relax"):
        elf = relax + ".elf"
        run(folder, relax + "-link", [
            llvm_tool("ld.lld"), *link_options, "-m", "elf64lriscv", "--eh-frame-hdr", "--" + relax,
            "-pie", "--dynamic-linker", loader, lib / "Scrt1.o", lib / "crti.o",
            "peer.o", "open64.o", *libraries, root / loader[1:], lib / "crtn.o",
            "-o", elf,
        ])
        linked = inspect_frames(folder, elf)
        disassembly = run(folder, relax + "-disassembly", [
            llvm_tool("llvm-objdump"), "--no-show-raw-insn", "-d", elf,
        ]).stdout
        check_rows(linked, disassembly, folder, elf)
        for mode in modes:
            tag = relax + ("-" + mode if mode else "") + "-qemu"
            argv = [os.environ["OPEN64_QEMU_RISCV64"], "-L", root, elf]
            run(folder, tag, argv + ([mode] if mode else []))


def check_call_rows(dump, assembly, folder, image):
    """Match plain frames by linked PC. The shared linker owns the image files."""
    spans = {}
    for entry in dump.split("FDE cie=")[1:]:
        bounds = re.search(r"pc=([a-fA-F0-9]+)\.+([a-fA-F0-9]+)", entry)
        start, end = (int(value, 16) for value in bounds.groups())
        assert start < end
        spans[start] = (end, re.findall(r"(?m)^\s*0x([0-9a-f]+): (CFA=.*)$", entry))
    for name in ("cross", "preserved", "floating", "large", "split", "nested"):
        label = re.search(r"(?m)^([0-9a-f]+) <_Z" + str(len(name)) + name + r"v>:", assembly)
        start = int(label[1], 16)
        end, rows = spans[start]
        calls = [int(pc, 16) for pc in re.findall(r"(?m)^\s*([0-9a-f]+):\s+jalr?\s", assembly)
                 if start <= int(pc, 16) < end]
        assert calls, name
        for pc in calls:
            row = [rules for addr, rules in rows if int(addr, 16) <= pc][-1]
            assert "X1=[CFA-" in row and "X8=[CFA-" in row, (name, pc, row)


def check_dynamic_rows(dump, assembly, folder, image):
    """Qualify actual relaxed call and cleanup PCs against the FP-based CFA."""
    start = int(re.search(r"(?m)^([0-9a-f]+) <_Z7dynamicli>:", assembly)[1], 16)
    end, table, rows = linked_frames(dump)[start]
    header = (folder / (image + "-sections.stdout")).read_text()
    section = re.search(r"\.except_table\s+PROGBITS\s+(\w+)\s+(\w+)\s+(\w+)", header)
    base, offset, size = (int(field, 16) for field in section.groups())
    assert base <= table < base + size
    data = (folder / image).read_bytes()[offset:offset + size]
    calls = [int(pc, 16) for pc in re.findall(
        r"(?m)^\s*([a-f0-9]+):\s+jalr?\s+.*<_Z7throughPVcli>", assembly)
             if start <= int(pc, 16) < end]
    assert len(calls) == 1
    call = calls[0]
    pads = [start + pad for begin, width, pad, action in cleanup_sites(data, table - base)
            if begin <= call - start < begin + width and pad and action == 0]
    assert len(pads) == 1 and start < pads[0] < end
    with (folder / (image + "-dynamic.txt")).open("w") as report:
        for pc in (call, pads[0]):
            rule = [rule for address, rule in rows if int(address, 16) <= pc][-1]
            assert rule.startswith("CFA=X8:") and "X1=[CFA-" in rule and "X8=[CFA-" in rule, rule
            print(hex(pc), hex(table), rule, file=report)


# Retain independent verdicts for the four original lifetime-matrix sources.
EXIT_TRACES = {"goto_out": 12, "break_out": 12, "continue_out": 112,
               "goto_inside": 21}


def check_transfer_frame(dump, assembly, folder, image):
    """Require linked call frames and the peer's exception boundary. A
    noexcept-only transfer fixture has no reason to originate a throw.
    """
    assert '"zPLR"' in dump and "LSDA Address:" in dump
    assert "_Z8exercisev" in assembly and "__cxa_begin_catch" in assembly


def check_transfer(folder, level, name):
    """Preserve the frozen payload. Compile its observer separately and
    check the ordered side effects on both linked RV64 images.
    """
    source = folder / (name + ".cc")
    shutil.copy2(name + ".cc", source)
    if name in EXIT_TRACES:
        peer = Path("transfer-peer.cc").read_text()
        (folder / "peer.cc").write_text(peer.replace("EXPECTED_TRACE", str(EXIT_TRACES[name])))
    else:
        shutil.copy2("transfer-control.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, source, "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    if name in EXIT_TRACES:
        # The first normal edge in this exercise must destroy its body
        # object before transferring. Later handler-only calls cannot count.
        body = whirl.split("_Z8exercisev>", 1)[1].split("FUNC_ENTRY", 1)[0]
        assert "_ZN4MarkD1Ev>" in body.split("GOTO L", 1)[0]
        assert "GOTO L" in body and "_Z8exercisev" in asm
        link_and_execute(folder, check_transfer_frame)
        return
    else:
        assert "_Unwind_Resume" in whirl and "__cxa_end_catch" in asm
    link_and_execute(folder, check_exception_frame)


# The first six inputs retain the original ABI study's exact source.
SPECIAL_TRACES = {"init_try": 13, "ctortry": 123, "ctor_explicit": 123,
                  "delegate": 12, "dtor_body": 321, "dtor_try": 12,
                  "subobject": 0}


def check_special(folder, level, name):
    """Require Open64 to own the protected calls and the appropriate ABI
    operations. The independent observer checks cleanup, propagation and order.
    """
    source = folder / (name + ".cc")
    shutil.copy2(source.name, source)
    peer = Path("special-peer.cc").read_text()
    (folder / "peer.cc").write_text(peer.replace("EXPECTED_EVENTS", str(SPECIAL_TRACES[name])))
    asm, whirl = compile_open64(folder, source, "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    assert "REGION" in whirl and "_Unwind_Resume" in asm
    if name in ("init_try", "ctortry", "dtor_try", "ctor_explicit"):
        assert "__cxa_begin_catch" in asm and "__cxa_end_catch" in asm
        assert "__cxa_rethrow" in asm
    if name == "delegate":
        assert "_ZN4ItemD1Ev" in whirl.split("_ZN4ItemC1Ev>", 1)[1].split("FUNC_ENTRY", 1)[0]
    link_and_execute(folder, check_transfer_frame)


# The peer checks the payload and the complete sequence independently.
OWNERSHIP = {"array_normal": (0, 321), "array_simple": (0, 321),
             "new_one": (41, 13), "new_array": (41, 213),
             "delete_one": (41, 13),
             "allocation_edges": ("41,41,41,41,41,92,41,41", "3213,3,13,213,13,0,3213,0"),
             "member_edges": ("0,41,41,41,41", "3214,4,14,214,3214")}


RESULT_LIFETIMES = {"static_ok", "static_retry", "result", "result_ok", "slot_abi", "static_edges"}


def check_result_lifetime(folder, level, name):
    """Verify slot or guard lowering before the linked observer checks ownership."""
    source = folder / (name + ".cc")
    shutil.copy2(source.name, source)
    shutil.copy2(name + "-peer.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, source, "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    if name.startswith("static_"):
        acquire = whirl.index("__cxa_guard_acquire>")
        release = whirl.index("__cxa_guard_release>", acquire)
        assert acquire < release
        if name != "static_ok":
            assert "__cxa_guard_abort" in asm
        if name == "static_edges":
            assert whirl.count("__cxa_guard_abort> #") >= 3
            register = whirl.index("__cxa_atexit>", acquire)
            assert acquire < register < release
    elif name == "slot_abi":
        assert "_Z7produceii" in asm and "_Z9from_peerii" in asm
    else:
        assert ".arg0" in whirl and "_Z1gv" in asm and "_ZN1RD1Ev" in asm
        if name == "result":
            assert "_Unwind_Resume" in asm and "_ZN1GD1Ev" in asm
    flags = ["--wrap=__cxa_atexit"] if name == "static_edges" else []
    link_and_execute(folder, check_exception_frame, flags)



def check_catch_parameter(folder, level, name):
    """Check parameter construction before handler entry and both exit paths."""
    source = folder / (name + ".cc")
    shutil.copy2(source.name, source)
    shutil.copy2(name + "-peer.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, source, "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    ctor = "_ZN1BC1ERKS_" if name == "catch_copy" else "_ZN5ValueC1ERKS_"
    query = whirl.index("__cxa_get_exception_ptr>")
    copy = whirl.index(ctor + ">", query)
    assert query < copy < whirl.index("__cxa_begin_catch>", copy)
    assert "_ZSt9terminatev" in asm and "__cxa_end_catch" in asm
    modes = ("", "2") if name == "catch_edges" else ("",)
    link_and_execute(folder, check_exception_frame, modes=modes)


def check_ownership(folder, level, name):
    """Build the frozen lifetime source and check its peer in both link modes."""
    payload, trace = OWNERSHIP[name]
    source = folder / (name + ".cc")
    shutil.copy2(source.name, source)
    observer = "ownership-control.cc" if name.endswith("_edges") else "ownership-peer.cc"
    peer = Path(observer).read_text().replace("EXPECTED_PAYLOADS", str(payload))
    peer = peer.replace("EXPECTED_PAYLOAD", str(payload)).replace("EXPECTED_TRACE", str(trace))
    (folder / "peer.cc").write_text(peer)
    asm, whirl = compile_open64(folder, source, "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    assert "_Z8exercisev" in asm and "REGION" in whirl
    if name == "array_simple":
        assert ".cxx.bind." not in whirl
    if name in ("new_one", "new_array", "delete_one"):
        assert "_Unwind_Resume" in asm
        assert ("_ZN1AdaEPv" if name == "new_array" else "_ZN1AdlEPv") in asm
    link_and_execute(folder, check_transfer_frame)


def check_contract(folder, level, name):
    """Compile one ABI contract, inspect its ownership evidence and run its peer."""
    shutil.copy2(name + ".cc", folder / (name + ".cc"))
    shutil.copy2(name + "-peer.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, folder / (name + ".cc"), "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    if name == "diamond":
        # Absolute RTTI must be relocated before the PIE becomes read-only.
        assert "_ZTV4Join:" in asm and "__cxa_throw" in asm and "__cxa_rethrow" in asm
        assert "__cxa_allocate_exception" in whirl and "__cxa_begin_catch" in whirl
        run(folder, "class-layout", [
            llvm_tool("llvm-readelf"), "-SWrs", "open64.o",
        ])
        sections = (folder / "class-layout.stdout").read_text()
        section = re.search(r"\[\s*(\d+)\]\s+\.data\.rel\.ro\s+PROGBITS.*\bWA\b", sections)
        assert section and re.search(r"OBJECT\s+\w+\s+\w+\s+" + section[1] + r"\s+_ZTV4Join\b", sections)
        assert re.search(r"R_RISCV_64.*_ZTI4Join", sections)
    elif name == "temporary":
        # The joined call can unwind without a lexical catch in this PU.
        # Observe the source-level paths independently of register choices.
        body = whirl.split("_Z8exercisei>", 1)[1].split("FUNC_ENTRY", 1)[0]
        assert ".temp.live" in body and "_Unwind_Resume" in body
        assert "_Unwind_Resume" in asm and "_ZN4ItemD1Ev" in asm
        link_and_execute(folder, check_exception_frame)
        return
    elif name == "prefix":
        # The constructor's pad must read the cursor before resuming the
        # original exception. The independent peer checks every prefix.
        body = whirl.split("_Z8exercisev>", 1)[1].split("FUNC_ENTRY", 1)[0]
        assert ".array.next" in body and "__cxa_begin_catch" not in body
        assert "_Unwind_Resume" in asm and "_ZN7ElementD1Ev" in asm
        link_and_execute(folder, check_exception_frame)
        return
    elif name == "lifetime":
        assert "__cxa_free_exception" in asm and "_Unwind_Resume" in asm
        assert "__cxa_free_exception" in whirl and ".cxx.bind." not in whirl
        # Wrap only direct references in this link. The successful throw's
        # destructor belongs to libc++abi, whose internal calls are untouched.
        link_and_execute(folder, check_exception_frame, [
            "--wrap=__cxa_allocate_exception", "--wrap=__cxa_free_exception"])
        return
    elif name == "boundary":
        assert "__cxa_begin_catch" in whirl and "_ZSt9terminatev" in asm
        # A real process boundary keeps termination observable, with an
        # outer handler present except for the deliberately uncaught case.
        link_and_execute(folder, check_exception_frame, modes=("", "1", "2", "3"))
        return
    else:
        assert name == "dynamic"
        assert re.search(r"\bsub x2,x2,x\d+", asm)
        assert ".cfi_def_cfa 8, 0" in asm
        link_and_execute(folder, check_dynamic_rows)
        return
    link_and_execute(folder, check_exception_frame)


def check_exception_frame(dump, assembly, folder, image):
    """Require the ABI peer and Open64 to link with protected unwind frames."""
    assert '"zPLR"' in dump and "LSDA Address:" in dump
    assert "__cxa_throw" in assembly


def check_bases(folder, level):
    """Check Open64 RTTI independently of linker coalescing and execute both peers."""
    for name in ("bases.hpp", "bases.cc"):
        shutil.copy2(name, folder / name)
    shutil.copy2("bases-peer.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, folder / "bases.cc", "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    assert "__cxa_begin_catch" in whirl and "__cxa_rethrow" in whirl
    # A base reference must be read before its owning exception is released.
    load = re.search(r"ILOAD .*?,Right,.*?\n.*?\.ret.val.*?\n.*?__cxa_end_catch", whirl)
    assert load, "missing protected read of the second base"
    # Read each Itanium VMI descriptor before weak RTTI can be coalesced
    # with the peer. Check the signed displacement and access bits together.
    def descriptor(name):
        """Read only the initialized words of one class descriptor."""
        body = asm.split("_ZTI" + name + ":", 1)[1].split("# end of initialization", 1)[0]
        return re.findall(r"(?m)^\s*\.[48]byte\s+(\S+)", body)[2:]

    assert descriptor("4Both") == ["0x0", "0x2", "_ZTI4Left", "0x2",
                                    "_ZTI5Right", "0x802"]
    assert descriptor("6Hidden")[-2:] == ["_ZTI5Right", "0x0"]
    assert int(descriptor("6Repeat")[0], 0) == 1
    assert int(descriptor("4Join")[0], 0) == 2
    for arm in ("2V1", "2V2"):
        fields = descriptor(arm)
        offset_flags = int(fields[-1], 0)
        assert fields[-2] == "_ZTI4Root" and offset_flags & 255 == 3
        assert offset_flags >> 63 == 1
    link_and_execute(folder, check_base_rows)


def check_base_rows(dump, assembly, folder, image):
    """Check the second and first base actions in source order before catch-all."""
    check_typed_rows(dump, assembly, folder, image, ("_ZTI5Right", "_ZTI4Left", None))


def check_typed(folder, level):
    """Test both ABI directions, local dispatch, mismatch and rethrow."""
    shutil.copy2("typed.cc", folder / "typed.cc")
    shutil.copy2("typed-peer.cc", folder / "peer.cc")
    asm, whirl = compile_open64(folder, folder / "typed.cc", "lp64d",
                                extra_flags=["-std=gnu++17", "-fPIC"], optimization=level)
    for name in ("__cxa_allocate_exception", "__cxa_throw", "__cxa_begin_catch",
                 "__cxa_end_catch", "__cxa_rethrow", "_Unwind_Resume"):
        assert any("CALL " in line and name in line for line in whirl.splitlines()), name
        assert name in asm, name
    for name in ("_ZTIi", "_ZTIl", "_ZTI4Item"):
        assert re.search(r"\.long\s+DW\.ref\." + name + r"-\.", asm), name
        assert asm.count("DW.ref." + name + ":") == 1
    assert '"zPLR"' in inspect_frames(folder, "open64.o")
    link_and_execute(folder, check_item_rows)


def check_item_rows(dump, assembly, folder, image):
    """Preserve the original scalar and object dispatch order."""
    check_typed_rows(dump, assembly, folder, image, ("_ZTIl", "_ZTIi", "_ZTI4Item", None))


def check_typed_rows(dump, assembly, folder, image, handlers):
    """Verify the linked dispatch range protects the call with a typed action."""
    sections = (folder / (image + "-sections.stdout")).read_text()
    section = re.search(r"\.except_table\s+PROGBITS\s+(\w+)\s+(\w+)\s+(\w+)", sections)
    base, offset, size = (int(field, 16) for field in section.groups())
    data = (folder / image).read_bytes()[offset:offset + size]
    start = int(re.search(r"(?m)^([0-9a-f]+) <_Z8dispatchi>:", assembly)[1], 16)
    entry = next(row for row in dump.split("FDE cie=")[1:]
                 if re.search(r"pc=0*" + format(start, "x") + r"\.", row))
    end = int(re.search(r"pc=[0-9a-f]+\.+([0-9a-f]+)", entry)[1], 16)
    table = int(re.search(r"LSDA Address: (?:0x)?([0-9a-f]+)", entry)[1], 16)
    assert base <= table < base + size and data[table - base:table - base + 2] == b"\xff\x9b"
    # Resolve each slot by its symbol, since a linkonce section may have
    # alignment padding before its pointer. The final catch-all stays null.
    symbols = run(folder, image + "-symbols", [
        llvm_tool("llvm-readelf"), "-sW", image,
    ]).stdout
    pos = table - base
    assert data[pos + 2] < 128
    type_base = pos + 3 + data[pos + 2]
    for index, symbol in enumerate(handlers, 1):
        slot = type_base - 4 * index
        assert pos < slot and slot + 4 <= len(data)
        delta = int.from_bytes(data[slot:slot + 4], "little", signed=True)
        if symbol is None:
            assert delta == 0
        else:
            ref = re.search(r"(?m)^\s*\d+:\s+([0-9a-f]+)\s+8\s+OBJECT.* DW\.ref\." +
                            symbol + r"$", symbols)
            assert ref and base + slot + delta == int(ref[1], 16), symbol
    calls = [int(pc, 16) for pc in re.findall(
        r"(?m)^\s*([0-9a-f]+):\s+jalr?\s+.*<_Z7foreigni>", assembly)
             if start <= int(pc, 16) < end]
    assert len(calls) == 1
    rows = cleanup_sites(data, table - base)
    hits = [(pad, action) for begin, width, pad, action in rows
            if begin <= calls[0] - start < begin + width]
    assert len(hits) == 1 and 0 < hits[0][0] < end - start and hits[0][1] > 0, hits
    (folder / (image + "-typed.txt")).write_text(
        f"dispatch call {calls[0]:#x} LSDA {table:#x} pad {start + hits[0][0]:#x} action {hits[0][1]}\n")


def main():
    """Leave the enrolled source, compiler logs and ELF evidence beside each case."""
    case = Path(sys.argv[1])
    level = case.read_text().strip()
    assert level in ("-O0", "-O1", "-O2", "-O3")
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    family = case.stem.split("-", 1)[1]
    if family in RESULT_LIFETIMES:
        check_result_lifetime(folder, level, family)
    elif family in ("catch_copy", "catch_edges"):
        check_catch_parameter(folder, level, family)
    elif family in OWNERSHIP:
        check_ownership(folder, level, family)
    elif family in SPECIAL_TRACES:
        check_special(folder, level, family)
    elif family in EXIT_TRACES or family == "transfer":
        check_transfer(folder, level, family)
    elif family in ("diamond", "lifetime", "boundary", "dynamic", "prefix", "temporary"):
        check_contract(folder, level, family)
    elif case.stem.endswith("-bases"):
        check_bases(folder, level)
    elif case.stem.endswith("-typed"):
        check_typed(folder, level)
    elif case.stem.endswith("-cleanup"):
        check_cleanup(folder, level)
    else:
        check_transit(folder, level)
    print("PASS", case.name)


if __name__ == "__main__":
    main()
