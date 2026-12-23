#!/usr/bin/env python3
"""Linux ARM64 executables expose function addresses and sizes to ELF tools."""
from pathlib import Path
import platform
import struct
import subprocess
import sys
import tempfile
import darkc_cache

PROGRAM = """
let count(n: Int64): Int64 =
  if n == 0 then 0 else 1 + count(n - 1)

let twice(n: Int64): Int64 = n * 2

Stdlib.printLine("answer " + Stdlib.Int64.toString(twice(count(21))))
"""


def check_symbols(image):
    assert image[:6] == b"\x7fELF\x02\x01"
    assert struct.unpack_from("<H", image, 18)[0] == 183  # EM_AARCH64
    entry, _, shoff = struct.unpack_from("<QQQ", image, 24)
    shentsize, shnum, shstrndx = struct.unpack_from("<HHH", image, 58)
    assert shnum >= 5 and shentsize == 64, "missing ELF section headers"
    sections = [struct.unpack_from("<IIQQQQIIQQ", image, shoff + i * shentsize)
                for i in range(shnum)]

    def data(section):
        return image[section[4]:section[4] + section[5]]

    def name(strings, offset):
        return strings[offset:strings.index(b"\0", offset)].decode()

    shstrings = data(sections[shstrndx])
    named = {name(shstrings, section[0]): (i, section)
             for i, section in enumerate(sections)}
    text_index, text = named[".text"]
    _, symtab = named[".symtab"]
    strtab_index, strtab = named[".strtab"]
    assert text[1:3] == (1, 6) and text[8] == 4
    assert symtab[1] == 2 and symtab[6:10] == (strtab_index, 1, 8, 24)
    assert data(symtab)[:24] == bytes(24), "missing null symbol"
    # The single PT_LOAD still ends before the symbol metadata.
    load_end = struct.unpack_from("<Q", image, 64 + 32)[0]
    assert text[4] + text[5] <= load_end <= symtab[4] < shoff
    functions = {}
    for offset in range(24, symtab[5], 24):
        name_offset, info, _, section, address, size = struct.unpack_from(
            "<IBBHQQ", image, symtab[4] + offset)
        assert info == 0x12 and section == text_index
        assert address % 4 == 0 and size > 0 and size % 4 == 0
        assert text[3] <= address < address + size <= text[3] + text[5]
        functions[name(data(strtab), name_offset)] = address
    assert functions["_start"] == entry
    assert "count" in functions and "twice" in functions, functions.keys()
    assert len({functions["_start"], functions["count"], functions["twice"]}) == 3


def main():
    if platform.system() != "Linux" or platform.machine() not in ("aarch64", "arm64"):
        print("ARM64 ELF symbol regression requires a Linux ARM64 host")
        return
    compiler = str(Path(sys.argv[1]).resolve())
    with tempfile.TemporaryDirectory(prefix="arm64-elf-symbols-") as temporary:
        directory = Path(temporary)
        source = directory / "program.dark"
        source.write_text(PROGRAM)
        note = directory / "note"
        note.write_text("ELF symbol regression\n")
        cache = darkc_cache.flags(compiler)
        for extra in ([], ["--note", str(note)], ["--leak-check"]):
            output = directory / "program"
            compiled = subprocess.run(
                [compiler, *cache, "-q", "--disable-opt-inline", *extra,
                 str(source), "-o", str(output)], capture_output=True, text=True, timeout=300)
            assert compiled.returncode == 0, compiled.stdout + compiled.stderr
            check_symbols(output.read_bytes())
            ran = subprocess.run([str(output)], capture_output=True, text=True, timeout=10)
            assert (ran.returncode, ran.stdout, ran.stderr) == (0, "answer 42\n", ""), ran
    print("ARM64 ELF symbols name compiled functions at their executable addresses")


if __name__ == "__main__":
    main()
