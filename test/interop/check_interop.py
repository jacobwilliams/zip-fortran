"""Cross-check archives written by zip-fortran against Python's zipfile and zlib.

Run from the repository root with:  pixi run -e py interop

1. Generates input files (text, CSV, random bytes) under test/tmp/interop/.
2. Runs example/interop_write.f90, which writes level0.zip .. level9.zip
   containing those inputs and the library's own sources, zip64.zip (the
   same with ZIP64 records forced) and many.zip (70000 entries, which
   needs a ZIP64 end record).
3. Checks that Python's zipfile reads every archive, every CRC matches and
   every entry has the expected contents, name, type and method.
4. Compares the compressed size of each level with zlib at the same level:
   the total must be within 10 percent.

With ZIP_LARGE_TESTS=1 it also writes and checks large.zip: entries over
4 GiB, stored and deflated, and an entry at an offset past 4 GiB (about
4.5 GB of disk).

Exits with status 1 if any check fails.
"""

import os
import pathlib
import random
import shutil
import subprocess
import sys
import zipfile
import zlib

OUT = pathlib.Path("test/tmp/interop")
TOLERANCE = 1.10
UTF8_NAME = "extras/naïve café.txt"

failures = []


def fail(msg):
    failures.append(msg)
    print("FAIL:", msg)


def make_inputs():
    """Deterministic inputs of different kinds."""
    inp = OUT / "inputs"
    inp.mkdir(parents=True, exist_ok=True)
    rng = random.Random(20260101)
    words = ("the of and to in is was that for it with as his on be at by had are "
             "but from or have an they which one you were all her she there would "
             "their we him been has when who will more no if out so said what up "
             "its about into than them can only other new some could time these two "
             "may then do first any my now such like our over man me even most made "
             "after also did many before must through back years where much your way "
             "compression archive deflate huffman fortran entropy window").split()
    lines = []
    for _ in range(40000):
        n = rng.randint(4, 14)
        lines.append(" ".join(rng.choice(words) for _ in range(n)).capitalize() + ".")
    (inp / "words.txt").write_text("\n".join(lines) + "\n", newline="\n")
    rows = ["id,x,y,label"]
    for i in range(30000):
        rows.append(f"{i},{rng.gauss(0, 1):.6f},{rng.uniform(-100, 100):.3f},{rng.choice(['a', 'bb', 'ccc'])}")
    (inp / "numbers.csv").write_text("\n".join(rows) + "\n", newline="\n")
    (inp / "noise.bin").write_bytes(rng.randbytes(300000))
    (inp / "pattern.bin").write_bytes(bytes((i * 7 + 3) % 251 for i in range(500000)))
    (inp / "zeros.bin").write_bytes(bytes(1000000))
    (inp / "tiny.txt").write_text("hi\n", newline="\n")
    files = sorted(inp.iterdir())
    files += sorted(pathlib.Path("src").glob("*.f90"))
    files += [pathlib.Path("LICENSE"), pathlib.Path("fpm.toml")]
    return [f.as_posix() for f in files]


def zlib_size(data, level):
    c = zlib.compressobj(level, zlib.DEFLATED, -15)
    return len(c.compress(data) + c.flush())


def check_level(level, files, path=None):
    if path is None:
        path = OUT / f"level{level}.zip"
    with zipfile.ZipFile(path) as zf:
        bad = zf.testzip()
        if bad is not None:
            fail(f"{path}: bad CRC or data in {bad}")
            return None
        expected = files + ["extras/", "extras/empty.txt", UTF8_NAME]
        names = zf.namelist()
        if names != expected:
            fail(f"{path}: names {names[:5]}... differ from {expected[:5]}...")
            return None
        if zf.comment != f"zip-fortran interop, level {level}".encode():
            fail(f"{path}: comment {zf.comment!r}")
        ours = theirs = 0
        for name in files:
            info = zf.getinfo(name)
            data = pathlib.Path(name).read_bytes()
            if zf.read(name) != data:
                fail(f"{path}: contents of {name}")
            if level == 0 and info.compress_type != zipfile.ZIP_STORED:
                fail(f"{path}: {name} should be stored at level 0")
            if info.compress_type == zipfile.ZIP_STORED and info.compress_size != len(data):
                fail(f"{path}: stored {name} has compress_size {info.compress_size}")
            if level > 0 and info.compress_size > len(data):
                fail(f"{path}: {name} grew ({info.compress_size} > {len(data)})")
            if level > 0 and len(data) > 0:
                ours += info.compress_size
                theirs += min(zlib_size(data, level), len(data))
        d = zf.getinfo("extras/")
        if not d.is_dir():
            fail(f"{path}: extras/ is not a directory")
        if zf.read("extras/empty.txt") != b"":
            fail(f"{path}: empty.txt is not empty")
        if zf.read(UTF8_NAME) != b"unicode name\n":
            fail(f"{path}: contents of the UTF-8 name")
        if not zf.getinfo(UTF8_NAME).flag_bits & 0x800:
            fail(f"{path}: UTF-8 flag not set")
        mode = zf.getinfo(files[0]).external_attr >> 16
        if mode != 0o100644:
            fail(f"{path}: Unix mode {oct(mode)}")
    if shutil.which("unzip"):
        r = subprocess.run(["unzip", "-tqq", str(path)], capture_output=True, text=True)
        if r.returncode != 0:
            fail(f"{path}: unzip -t: {r.stdout}{r.stderr}")
    return ours, theirs


def check_zip64(files):
    path = OUT / "zip64.zip"
    check_level(6, files, path)
    data = path.read_bytes()
    if data.count(b"PK\x06\x06") != 1 or data.count(b"PK\x06\x07") != 1:
        fail(f"{path}: expected one ZIP64 end record and locator")
    with zipfile.ZipFile(path) as zf:
        for info in zf.infolist():
            if info.extract_version < 45:
                fail(f"{path}: {info.filename} has version needed {info.extract_version}")


def check_many():
    path = OUT / "many.zip"
    with zipfile.ZipFile(path) as zf:
        names = zf.namelist()
        if len(names) != 70000:
            fail(f"{path}: {len(names)} entries, expected 70000")
            return
        for i in (1, 65535, 65536, 70000):
            name = f"m/{i}.txt"
            if zf.read(name) != name.encode():
                fail(f"{path}: contents of {name}")
    if b"PK\x06\x06" not in path.read_bytes()[-200:]:
        fail(f"{path}: no ZIP64 end record")


def check_large(fpm):
    subprocess.run([fpm, "run", "--profile", "release", "--example", "interop_write", "--",
                    "--large", OUT.as_posix()], check=True)
    path = OUT / "large.zip"
    big = 4 * 1024**3 + 12345
    with zipfile.ZipFile(path) as zf:
        infos = zf.infolist()
        if [i.filename for i in infos] != ["stored.bin", "deflated.bin", "after.txt"]:
            fail(f"{path}: names")
            return
        if infos[0].file_size != big or infos[0].compress_size != big:
            fail(f"{path}: stored sizes")
        if infos[1].file_size != big or infos[2].header_offset <= 2**32:
            fail(f"{path}: deflated size or offset")
        bad = zf.testzip()
        if bad is not None:
            fail(f"{path}: bad CRC or data in {bad}")
        if zf.read("after.txt") != b"after\n":
            fail(f"{path}: after.txt")
    if shutil.which("unzip"):
        r = subprocess.run(["unzip", "-tqq", str(path)], capture_output=True, text=True)
        if r.returncode != 0:
            fail(f"{path}: unzip -t: {r.stdout}{r.stderr}")
    path.unlink()
    print("large.zip (over 4 GiB): checked")


def main():
    if OUT.exists():
        shutil.rmtree(OUT)
    files = make_inputs()
    fpm = shutil.which("fpm")
    if fpm is None:
        sys.exit("fpm not found")
    subprocess.run([fpm, "run", "--profile", "release", "--example", "interop_write", "--",
                    OUT.as_posix(), *files], check=True)

    total_in = sum(pathlib.Path(f).stat().st_size for f in files)
    print(f"\n{len(files)} files, {total_in} bytes")
    print(f"{'level':>5} {'zip-fortran':>12} {'zlib':>12} {'ratio':>7}")
    for level in range(10):
        sizes = check_level(level, files)
        if sizes is None or level == 0:
            continue
        ours, theirs = sizes
        ratio = ours / theirs
        print(f"{level:>5} {ours:>12} {theirs:>12} {ratio:>7.3f}")
        if ratio > TOLERANCE:
            fail(f"level {level}: {ratio:.3f} times zlib's size (limit {TOLERANCE})")

    check_zip64(files)
    check_many()
    print("zip64.zip (forced ZIP64) and many.zip (70000 entries): checked")
    if os.environ.get("ZIP_LARGE_TESTS") == "1":
        check_large(fpm)

    if failures:
        print(f"\n{len(failures)} check(s) failed")
        sys.exit(1)
    print("\nall interop checks passed")


if __name__ == "__main__":
    main()
