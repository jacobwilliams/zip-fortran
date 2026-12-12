"""Cross-check archives written by zip-fortran against Python's zipfile and zlib.

Run from the repository root with:  pixi run -e py interop

1. Generates input files (text, CSV, random bytes) under build/tmp/interop/.
2. Runs example/interop_write.f90, which writes level0.zip .. level9.zip
   containing those inputs and the library's own sources, zip64.zip (the
   same with ZIP64 records forced) and many.zip (70000 entries, which
   needs a ZIP64 end record).
3. Checks that Python's zipfile reads every archive, every CRC matches and
   every entry has the expected contents, name, type and method.
4. Compares the compressed size of each level with zlib at the same level:
   the total must be within 10 percent. Does the same for the Zstandard
   archives zstd1.zip .. zstd19.zip against libzstd (Python's
   compression.zstd), within 3 percent.
5. Writes archives with Python (entry comments, an extra field, CP437
   names, data descriptors, ZIP64, Zstandard), has zip-fortran modify them in place
   (remove, rename, extract and remove, add) and checks the result.
6. Runs every zipf command and checks its effect with Python.

With ZIP_LARGE_TESTS=1 it also writes and checks large.zip: entries over
4 GiB, stored, deflated and Zstandard, and an entry at an offset past 4 GiB (about
4.5 GB of disk).

Exits with status 1 if any check fails.
"""

import io
import os
import pathlib
import random
import shutil
import subprocess
import sys
import zipfile
import zlib
from compression import zstd

OUT = pathlib.Path("build/tmp/interop")
TOLERANCE = 1.10
ZSTD_TOLERANCE = 1.03
ZSTD_LEVELS = (1, 3, 9, 19)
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


def zstd_size(data, level):
    return len(zstd.compress(data, level))


def check_level(level, files, path=None, method=zipfile.ZIP_DEFLATED):
    """Check one archive of write_set; return (our size, the reference's size)."""
    is_zstd = method == zipfile.ZIP_ZSTANDARD
    if path is None:
        path = OUT / (f"zstd{level}.zip" if is_zstd else f"level{level}.zip")
    label = "zstd level" if is_zstd else "level"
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
        if zf.comment != f"zip-fortran interop, {label} {level}".encode():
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
            if level > 0 and info.compress_type not in (method, zipfile.ZIP_STORED):
                fail(f"{path}: {name} has method {info.compress_type}")
            if level > 0 and len(data) > 0:
                ours += info.compress_size
                ref = zstd_size(data, level) if is_zstd else zlib_size(data, level)
                theirs += min(ref, len(data))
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
    if shutil.which("unzip") and not is_zstd:   # Info-ZIP's unzip 6.00 predates Zstandard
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


class Unseekable(io.RawIOBase):
    """Write-only stream without seek: makes zipfile write data descriptors."""

    def __init__(self):
        self.data = bytearray()

    def writable(self):
        return True

    def write(self, b):
        self.data += b
        return len(b)


MODIFY_BASE = [  # (name, data, comment)
    ("keep1.txt", b"first kept\n" * 50, b"comment one"),
    ("remove_me.txt", b"to be removed\n", b""),
    ("rename_me.txt", b"to be renamed\n" * 100, b"renamed comment"),
    ("extract_me.txt", b"extract me\n", b""),
    ("keep2.bin", bytes(range(256)) * 40, b""),
    ("caf\u00e9.txt", b"utf-8 name\n", "caf\u00e9 comment".encode()),
]
EXTRA = b"UT\x05\x00\x01\x00\x00\x00\x60"   # extended timestamp (0x5455)


def make_modify_bases():
    """Python-written archives for --modify, one per flavour."""
    bases = {}
    for flavour in ("plain", "descriptor", "zip64", "zstd"):
        stream = Unseekable() if flavour == "descriptor" else io.BytesIO()
        saved = zipfile.ZIP64_LIMIT
        method = zipfile.ZIP_ZSTANDARD if flavour == "zstd" else zipfile.ZIP_DEFLATED
        with zipfile.ZipFile(stream, "w", method) as zf:
            for name, data, comment in MODIFY_BASE:
                zi = zipfile.ZipInfo(name, (2024, 5, 6, 7, 8, 10))
                zi.compress_type = method
                zi.comment = comment
                zi.extra = EXTRA
                with zf.open(zi, "w", force_zip64=(flavour == "zip64")) as f:
                    f.write(data)
            zf.comment = b"python base, " + flavour.encode()
            if flavour == "zip64":
                zipfile.ZIP64_LIMIT = 0
        zipfile.ZIP64_LIMIT = saved
        data = stream.data if flavour == "descriptor" else stream.getvalue()
        path = OUT / f"modify_{flavour}.zip"
        path.write_bytes(bytes(data))
        bases[flavour] = path
    return bases


def check_modified(path, flavour):
    expected = ["keep1.txt", "renamed/done.txt", "keep2.bin", "caf\u00e9.txt", "added.txt", "added_dir/"]
    contents = {name: data for name, data, _ in MODIFY_BASE}
    contents["renamed/done.txt"] = contents["rename_me.txt"]
    contents["added.txt"] = b"extracted: extract me\n"
    comments = {name: c for name, _, c in MODIFY_BASE}
    comments["renamed/done.txt"] = comments["rename_me.txt"]
    with zipfile.ZipFile(path) as zf:
        if zf.namelist() != expected:
            fail(f"{path}: names {zf.namelist()}")
            return
        bad = zf.testzip()
        if bad is not None:
            fail(f"{path}: bad CRC or data in {bad}")
        if zf.comment != b"python base, " + flavour.encode():
            fail(f"{path}: archive comment {zf.comment!r}")
        for name in expected[:-1]:
            if zf.read(name) != contents[name]:
                fail(f"{path}: contents of {name}")
        for name in expected[:4]:
            info = zf.getinfo(name)
            if info.comment != comments[name]:
                fail(f"{path}: comment of {name}: {info.comment!r}")
            if EXTRA not in info.extra:
                fail(f"{path}: extra field of {name} lost: {info.extra!r}")
            if info.date_time != (2024, 5, 6, 7, 8, 10):
                fail(f"{path}: date of {name}")
        if not zf.getinfo("added_dir/").is_dir():
            fail(f"{path}: added_dir/ is not a directory")
    if shutil.which("unzip") and flavour != "zstd":
        r = subprocess.run(["unzip", "-tqq", str(path)], capture_output=True, text=True)
        if r.returncode != 0:
            fail(f"{path}: unzip -t: {r.stdout}{r.stderr}")


def zipf(fpm, *args, ok=True):
    r = subprocess.run([fpm, "run", "--profile", "release", "zipf", "--", *args],
                       capture_output=True)
    if ok and r.returncode != 0:
        fail(f"zipf {' '.join(args)}: exit {r.returncode}: {r.stderr.decode(errors='replace')}")
    return r


def check_cli(fpm, files):
    arc = (OUT / "cli.zip").as_posix()
    some = files[:4]
    zipf(fpm, "c", arc, "-9", *some)
    with zipfile.ZipFile(arc) as zf:
        if zf.namelist() != some or zf.testzip() is not None:
            fail(f"zipf c: {zf.namelist()}")
    listing = zipf(fpm, "l", arc).stdout.decode()
    if not all(name in listing for name in some) or f"{len(some)} entries" not in listing:
        fail(f"zipf l: {listing}")
    if b"OK" not in zipf(fpm, "t", arc).stdout:
        fail("zipf t")
    if zipf(fpm, "p", arc, some[0]).stdout != pathlib.Path(some[0]).read_bytes():
        fail("zipf p: output differs")
    out = OUT / "cli_out"
    zipf(fpm, "x", arc, "-d", out.as_posix())
    for name in some:
        if (out / name).read_bytes() != pathlib.Path(name).read_bytes():
            fail(f"zipf x: {name}")
    zipf(fpm, "a", arc, "-0", "LICENSE")
    zipf(fpm, "r", arc, some[1], "renamed.bin")
    zipf(fpm, "d", arc, some[2])
    with zipfile.ZipFile(arc) as zf:
        expected = [some[0], "renamed.bin", some[3], "LICENSE"]
        if zf.namelist() != expected or zf.testzip() is not None:
            fail(f"zipf a/r/d: {zf.namelist()}")
        elif zf.getinfo("LICENSE").compress_type != zipfile.ZIP_STORED:
            fail("zipf a -0: not stored")
        elif zf.read("renamed.bin") != pathlib.Path(some[1]).read_bytes():
            fail("zipf r: contents")
    zarc = (OUT / "cli_zstd.zip").as_posix()
    zipf(fpm, "c", zarc, "--zstd", "-19", *some)
    with zipfile.ZipFile(zarc) as zf:
        if zf.namelist() != some or zf.testzip() is not None:
            fail(f"zipf c --zstd: {zf.namelist()}")
        elif not any(i.compress_type == zipfile.ZIP_ZSTANDARD for i in zf.infolist()):
            fail("zipf c --zstd: no Zstandard entry")
    if "Zstd" not in zipf(fpm, "l", zarc).stdout.decode():
        fail("zipf l: Zstandard entries not listed as Zstd")
    if zipf(fpm, "c", zarc, "--zstd", "-20", some[0], ok=False).returncode != 1:
        fail("zipf c --zstd -20 should exit 1")
    if zipf(fpm, "d", arc, "no-such-entry", ok=False).returncode != 1:
        fail("zipf d of a missing entry should exit 1")
    if zipf(fpm, "bogus", arc, ok=False).returncode != 2:
        fail("zipf with an unknown command should exit 2")
    with zipfile.ZipFile(arc) as zf:
        if len(zf.namelist()) != 4:
            fail("failed zipf d changed the archive")
    print("zipf commands: checked")


def check_large(fpm):
    subprocess.run([fpm, "run", "--profile", "release", "--example", "interop_write", "--",
                    "--large", OUT.as_posix()], check=True)
    path = OUT / "large.zip"
    big = 4 * 1024**3 + 12345
    with zipfile.ZipFile(path) as zf:
        infos = zf.infolist()
        if [i.filename for i in infos] != ["stored.bin", "deflated.bin", "zstd.bin", "after.txt"]:
            fail(f"{path}: names")
            return
        if infos[0].file_size != big or infos[0].compress_size != big:
            fail(f"{path}: stored sizes")
        if infos[1].file_size != big or infos[2].header_offset <= 2**32:
            fail(f"{path}: deflated size or offset")
        if infos[2].file_size != big or infos[2].compress_type != zipfile.ZIP_ZSTANDARD:
            fail(f"{path}: zstd size or method")
        bad = zf.testzip()
        if bad is not None:
            fail(f"{path}: bad CRC or data in {bad}")
        if zf.read("after.txt") != b"after\n":
            fail(f"{path}: after.txt")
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

    print(f"\n{'zstd':>5} {'zip-fortran':>12} {'libzstd':>12} {'ratio':>7}")
    for level in ZSTD_LEVELS:
        sizes = check_level(level, files, method=zipfile.ZIP_ZSTANDARD)
        if sizes is None:
            continue
        ours, theirs = sizes
        ratio = ours / theirs
        print(f"{level:>5} {ours:>12} {theirs:>12} {ratio:>7.3f}")
        if ratio > ZSTD_TOLERANCE:
            fail(f"zstd level {level}: {ratio:.3f} times libzstd's size (limit {ZSTD_TOLERANCE})")

    check_zip64(files)
    check_many()
    print("zip64.zip (forced ZIP64) and many.zip (70000 entries): checked")
    for flavour, path in make_modify_bases().items():
        subprocess.run([fpm, "run", "--profile", "release", "--example", "interop_write", "--",
                        "--modify", path.as_posix()], check=True)
        check_modified(path, flavour)
    print("Python archives modified by zip-fortran (plain, data descriptors, ZIP64, Zstandard): checked")
    check_cli(fpm, files)
    if os.environ.get("ZIP_LARGE_TESTS") == "1":
        check_large(fpm)

    if failures:
        print(f"\n{len(failures)} check(s) failed")
        sys.exit(1)
    print("\nall interop checks passed")


if __name__ == "__main__":
    main()
