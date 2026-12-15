"""Benchmark zip-fortran against zlib and libzstd (through Python) and Info-ZIP zip/unzip.

Run from the repository root with:  pixi run -e py bench

A deterministic corpus of about 40 MB (English-like text, CSV numbers,
Fortran source, and incompressible bytes) is written to build/tmp/bench/.
example/bench.f90 (release build) times CRC-32, writing a one-entry archive
at levels 1, 6 and 9, testing it (inflate + CRC) and extracting it to a file.
The same operations are timed with Python's zlib and zipfile, and with the
zip and unzip commands if they are installed. Every time is the best of 3.
Zstandard archives (levels 1 to 19) are compared with Python's zipfile and
compression.zstd (libzstd); levels 16 to 19 are written only once. The
deflate operations are also timed with fortzip (https://github.com/lazy-fortran/fortzip),
another Fortran library, by example/fortzip_bench (a project of its own,
which fpm fetches fortzip for).

"decompress" times decoding alone, without the CRC: zip-fortran's
inflate_bytes and zstd_decompress_bytes, and Python's zlib.decompress and
compression.zstd.decompress, and fortzip's inflate_raw, on the same bytes
(the raw data of the archives example/bench.f90 wrote), held in memory.
"""

import pathlib
import random
import shutil
import subprocess
import sys
import time
import zipfile
import zlib
from compression import zstd

OUT = pathlib.Path("build/tmp/bench")
LEVELS = (1, 6, 9)
ZSTD_LEVELS = tuple(range(1, 20))
SLOW_LEVEL = 16  # Zstandard levels from here on are written once
REPEATS = 3


def make_corpus(path):
    rng = random.Random(7)
    words = ("the of and to in is was that for it with as his on be at by had are but from or "
             "have an they which one you were her all she there would their we him been has when "
             "who will more no if out so said what up its about into than them can only other new "
             "compression archive deflate huffman fortran window entropy").split()
    parts = []
    text = []
    for _ in range(250_000):
        text.append(" ".join(rng.choice(words) for _ in range(rng.randint(4, 14))).capitalize() + ".")
    parts.append(("\n".join(text) + "\n").encode())
    rows = [f"{i},{rng.gauss(0, 1):.6f},{rng.uniform(-1e3, 1e3):.3f},{rng.choice('ABCDE')}" for i in range(500_000)]
    parts.append(("\n".join(rows) + "\n").encode())
    src = b"".join(p.read_bytes() for p in sorted(pathlib.Path("src").glob("*.f90")))
    parts.append(src * max(1, 8_000_000 // len(src)))
    parts.append(rng.randbytes(8_000_000))
    data = b"".join(parts)
    path.write_bytes(data)
    return data


def best(fn, repeats=REPEATS):
    t = float("inf")
    for _ in range(repeats):
        t0 = time.perf_counter()
        fn()
        t = min(t, time.perf_counter() - t0)
    return t


def python_times(corpus, data):
    res = {"crc32": (best(lambda: zlib.crc32(data)), len(data), len(data))}
    runs = [("", zipfile.ZIP_DEFLATED, lev) for lev in LEVELS]
    runs += [("z", zipfile.ZIP_ZSTANDARD, lev) for lev in ZSTD_LEVELS]
    for prefix, method, lev in runs:
        arc = OUT / f"py_{prefix}{lev}.zip"

        def write():
            with zipfile.ZipFile(arc, "w", method, compresslevel=lev) as zf:
                zf.write(corpus, "data")

        res[f"{prefix}write_{lev}"] = (best(write, 1 if lev >= SLOW_LEVEL else REPEATS), len(data), arc.stat().st_size)
        with zipfile.ZipFile(arc) as zf:
            csize = zf.getinfo("data").compress_size

        def read():
            with zipfile.ZipFile(arc) as zf:
                zf.testzip()

        def extract():
            with zipfile.ZipFile(arc) as zf, zf.open("data") as src, open(OUT / f"py_{prefix}{lev}.out", "wb") as dst:
                shutil.copyfileobj(src, dst, 1 << 20)

        res[f"{prefix}read_{lev}"] = (best(read), csize, len(data))
        res[f"{prefix}extract_{lev}"] = (best(extract), csize, len(data))

        raw = raw_entry(OUT / f"bench_{prefix}{lev}.zip")
        if prefix:
            decompress = lambda: zstd.decompress(raw)
        else:
            decompress = lambda: zlib.decompress(raw, -15, len(data))
        if decompress() != data:
            sys.exit(f"decompress_{prefix}{lev}: wrong output")
        res[f"{prefix}decompress_{lev}"] = (best(decompress), len(raw), len(data))
    return res


def raw_entry(arc):
    """The compressed data of the one entry of an archive written by zip-fortran."""
    with zipfile.ZipFile(arc) as zf:
        info = zf.infolist()[0]
    b = arc.read_bytes()
    start = info.header_offset + 30 + int.from_bytes(b[26:28], "little") + int.from_bytes(b[28:30], "little")
    return b[start:start + info.compress_size]


def infozip_times(corpus, data):
    if not (shutil.which("zip") and shutil.which("unzip")):
        return None
    res = {}
    for lev in LEVELS:
        arc = OUT / f"iz_{lev}.zip"

        def write():
            arc.unlink(missing_ok=True)
            subprocess.run(["zip", "-q", "-j", f"-{lev}", str(arc), str(corpus)], check=True)

        res[f"write_{lev}"] = (best(write), len(data), arc.stat().st_size)
        res[f"read_{lev}"] = (best(lambda: subprocess.run(["unzip", "-tqq", str(arc)], check=True)), 0, len(data))
        res[f"extract_{lev}"] = (best(lambda: subprocess.run(["unzip", "-oqq", str(arc), "-d", str(OUT / "iz_out")],
                                                             check=True)), 0, len(data))
    return res


def fortran_times(corpus, fortzip=False):
    """zip-fortran's times from example/bench.f90, or (fortzip=True) fortzip's
    from example/fortzip_bench, which reads the archives the first one wrote."""
    fpm = shutil.which("fpm") or sys.exit("fpm not found")
    args = [OUT.resolve().as_posix(), corpus.resolve().as_posix()]
    if fortzip:
        r = subprocess.run([fpm, "run", "--profile", "release", "--", *args], cwd="example/fortzip_bench",
                           check=True, capture_output=True, text=True)
    else:
        r = subprocess.run([fpm, "run", "--profile", "release", "--example", "bench", "--", *args],
                           check=True, capture_output=True, text=True)
    res = {}
    for line in r.stdout.splitlines():
        fields = line.split()
        if len(fields) == 4 and fields[0].split("_")[0] in ("crc32", "write", "read", "extract", "decompress",
                                                             "zwrite", "zread", "zextract", "zdecompress"):
            res[fields[0]] = (float(fields[1]), int(fields[2]), int(fields[3]))
    return res


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    corpus = OUT / "corpus.bin"
    data = make_corpus(corpus)
    mb = len(data) / 1e6
    ours = fortran_times(corpus)
    fz = fortran_times(corpus, fortzip=True)
    py = python_times(corpus, data)
    iz = infozip_times(corpus, data)

    print(f"corpus: {mb:.1f} MB (text, CSV, Fortran source, random bytes); best of {REPEATS}\n")
    head = f"{'operation':<13} {'zip-fortran':>16} {'Python zlib':>16}"
    if iz:
        head += f" {'Info-ZIP':>16}"
    print(head + f" {'ratio to zlib':>14}")
    print("-" * len(head + " " * 15))
    rows = ["crc32"] + [f"{op}_{lev}" for lev in LEVELS for op in ("write", "read", "extract", "decompress")]
    for name in rows:
        t, _, _ = ours[name]
        line = f"{name:<13} {mb / t:>11.0f} MB/s {mb / py[name][0]:>11.0f} MB/s"
        if iz:
            line += f" {mb / iz[name][0]:>11.0f} MB/s" if name in iz else f" {'':>16}"
        line += f" {t / py[name][0]:>13.2f}x"
        print(line)
    print("\ncompressed size (bytes)")
    for lev in LEVELS:
        line = f"level {lev}: zip-fortran {ours[f'write_{lev}'][2]:>10}   zlib {py[f'write_{lev}'][2]:>10}"
        if iz:
            line += f"   Info-ZIP {iz[f'write_{lev}'][2]:>10}"
        print(line)

    print(f"\nZstandard\n{'operation':<15} {'zip-fortran':>16} {'Python libzstd':>16} {'ratio':>8}")
    print("-" * 59)
    for lev in ZSTD_LEVELS:
        for op in ("write", "read", "extract", "decompress"):
            name = f"z{op}_{lev}"
            t = ours[name][0]
            print(f"{name:<15} {mb / t:>11.1f} MB/s {mb / py[name][0]:>11.1f} MB/s {t / py[name][0]:>7.2f}x")
    print("\ncompressed size (bytes)")
    for lev in ZSTD_LEVELS:
        print(f"zstd level {lev:>2}: zip-fortran {ours[f'zwrite_{lev}'][2]:>10}   libzstd {py[f'zwrite_{lev}'][2]:>10}")
    print(f"\nfortzip (deflate)\n{'operation':<13} {'zip-fortran':>16} {'fortzip':>16} {'ratio':>8}")
    print("-" * 57)
    for name in rows:
        t = ours[name][0]
        print(f"{name:<13} {mb / t:>11.0f} MB/s {mb / fz[name][0]:>11.0f} MB/s {t / fz[name][0]:>7.2f}x")
    print("\ncompressed size (bytes)")
    for lev in LEVELS:
        print(f"level {lev}: zip-fortran {ours[f'write_{lev}'][2]:>10}   fortzip {fz[f'write_{lev}'][2]:>10}")
    print("\nMB/s are of uncompressed data. 'ratio to zlib' is zip-fortran's time over Python's (lower is better).")
    print("Python's archive sizes include headers; zip-fortran's is the entry's compressed size.")


if __name__ == "__main__":
    main()
