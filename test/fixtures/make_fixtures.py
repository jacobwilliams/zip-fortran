"""Generate the ZIP fixtures used by the zip-fortran test suite.

Usage:  pixi run -e py fixtures      (or: python make_fixtures.py OUTDIR)

Valid archives are written with Python's zipfile module, which is the
interoperability reference; Zstandard frames come from libzstd through
Python's compression.zstd (Python 3.14 or later). Malformed archives are made by patching bytes of a
valid one, so each exercises one specific check.

The output is deterministic (fixed timestamps, attributes and creator OS) and
is committed, so the Fortran tests never need Python. The file contents here
must stay in sync with test/fixture_data.f90.
"""

import contextlib
import io
import random
import struct
import sys
import zipfile
from pathlib import Path

from compression import zstd  # Python 3.14+: libzstd, the Zstandard reference

DATE_TIME = (2024, 1, 2, 3, 4, 6)  # DOS time has 2-second resolution

# --- contents (keep in sync with test/fixture_data.f90) -----------------------
HELLO = b"Hello, World!\n"
BINARY = bytes(range(256)) * 4                                  # 1024 bytes
BIG = bytes(((i * 7 + 3) % 251) for i in range(100_000))         # spans 2 x 64 KiB chunks
UTF8_NAME = "héllo_wörld_日本.txt"
UTF8_DATA = b"unicode\n"

FILES = [  # (name, data) in archive order; None data = directory
    ("hello.txt", HELLO),
    ("empty.txt", b""),
    ("dir/", None),
    ("dir/binary.bin", BINARY),
    ("dir/sub/big.bin", BIG),
]


# Data for levels.zip: checked through CRC and size, not compared byte by byte.
SHORT = b"hello hello hello\n"                                   # small: fixed Huffman


def pseudo_text(n_words, seed):
    """Deterministic English-like text (dynamic Huffman, long matches)."""
    words = ("the of and to in is was that for it with as his on be at by had are but from "
             "or have an they which one you were her all she there would their we him been "
             "zip deflate fortran archive window huffman").split()
    rng = random.Random(seed)
    return " ".join(rng.choice(words) for _ in range(n_words)).encode() + b"\n"


TEXT = pseudo_text(30_000, 42)                                    # ~140 KB: wraps the 64 KiB window
RANDOM = random.Random(1).randbytes(70_000)                       # incompressible: stored blocks
REPEAT = b"a" * 1_000_000                                         # distance-1 matches, ratio ~1000
CP437_NAME = bytes(range(128, 256)) + b".txt"


def info(name, compress, comment=b""):
    zi = zipfile.ZipInfo(name, DATE_TIME)
    zi.compress_type = compress
    zi.create_system = 3  # Unix, regardless of where this script runs
    if name.endswith("/"):
        zi.external_attr = (0o40755 << 16) | 0x10
    else:
        zi.external_attr = 0o100644 << 16
    zi.comment = comment
    return zi


def build(entries, compress, comment=b"", fp=None, level=None, force_zip64=False):
    """entries: list of (name, data[, entry_comment[, level]]). Returns bytes."""
    buf = fp if fp is not None else io.BytesIO()
    with zipfile.ZipFile(buf, "w") as zf:
        for e in entries:
            name, data = e[0], e[1]
            ecomment = e[2] if len(e) > 2 else b""
            elevel = e[3] if len(e) > 3 else level
            zi = info(name, compress, ecomment)
            if force_zip64:
                zi.compress_level = elevel
                with zf.open(zi, "w", force_zip64=True) as f:
                    f.write(data or b"")
            else:
                zf.writestr(zi, b"" if data is None else data, compresslevel=elevel)
        zf.comment = comment
    return buf.getvalue() if fp is None else None


class Unseekable(io.RawIOBase):
    """Write-only stream without tell/seek: makes zipfile use data descriptors."""

    def __init__(self):
        self.data = bytearray()

    def writable(self):
        return True

    def write(self, b):
        self.data += b
        return len(b)


@contextlib.contextmanager
def always_zip64():
    """Make zipfile use ZIP64 records for everything it can, however small."""
    saved = zipfile.ZIP64_LIMIT, zipfile.ZIP_FILECOUNT_LIMIT
    zipfile.ZIP64_LIMIT, zipfile.ZIP_FILECOUNT_LIMIT = 0, 0
    try:
        yield
    finally:
        zipfile.ZIP64_LIMIT, zipfile.ZIP_FILECOUNT_LIMIT = saved


# --- helpers for patching -----------------------------------------------------
def find_eocd(b):
    return b.rindex(b"PK\x05\x06")


def cd_offset(b):
    return struct.unpack_from("<I", b, find_eocd(b) + 16)[0]


def first_lfh_data(b):
    """(offset of first local header, offset of its data)."""
    n, m = struct.unpack_from("<HH", b, 26)
    return 0, 30 + n + m


def patch(b, offset, fmt, value):
    b = bytearray(b)
    struct.pack_into(fmt, b, offset, value)
    return bytes(b)


def main(outdir):
    out = Path(outdir)
    bad = out / "bad"
    bad.mkdir(parents=True, exist_ok=True)

    def save(path, data):
        path.write_bytes(data)
        print(f"  {path.relative_to(out.parent)}  ({len(data)} bytes)")

    # --- valid archives -------------------------------------------------------
    stored = build(FILES, zipfile.ZIP_STORED, comment=b"stored fixture")
    save(out / "stored.zip", stored)
    save(out / "deflated.zip", build(FILES, zipfile.ZIP_DEFLATED, comment=b"deflated fixture"))
    save(out / "empty.zip", build([], zipfile.ZIP_STORED))
    save(out / "utf8.zip", build([(UTF8_NAME, UTF8_DATA)], zipfile.ZIP_STORED))
    save(out / "comments.zip",
         build([("a.txt", HELLO, b"entry comment")], zipfile.ZIP_STORED, comment=b"archive comment"))
    # Self-extractor style: junk before the archive shifts every offset.
    save(out / "prefixed.zip", b"#!/bin/sh\necho 'not zip data'\nexit 0\n" + stored)

    s = Unseekable()
    build([("hello.txt", HELLO), ("dir/binary.bin", BINARY)], zipfile.ZIP_STORED, fp=s)
    save(out / "descriptor.zip", bytes(s.data))

    # Encrypted flag (bit 0) set in both local and central headers.
    enc = build([("secret.txt", HELLO)], zipfile.ZIP_STORED)
    enc = patch(enc, 6, "<H", 1)
    enc = patch(enc, cd_offset(enc) + 8, "<H", 1)
    save(out / "encrypted.zip", enc)

    # Deflate variety: stored blocks (level 0, random data), fixed and dynamic
    # Huffman, long runs, and output larger than the 64 KiB window.
    save(out / "levels.zip", build([
        ("short.txt", SHORT, b"", 6),
        ("text_level0.txt", TEXT[:20_000], b"", 0),
        ("text_level1.txt", TEXT, b"", 1),
        ("text_level9.txt", TEXT, b"", 9),
        ("random.bin", RANDOM, b"", 6),
        ("repeat.bin", REPEAT, b"", 9),
        ("empty.bin", b"", b"", 6),
    ], zipfile.ZIP_DEFLATED))
    # Small dynamic-Huffman archive: the base for deflate fuzzing.
    save(out / "small_deflated.zip", build([
        ("a.txt", pseudo_text(60, 7)),
        ("b.txt", SHORT),
    ], zipfile.ZIP_DEFLATED))

    # Name in CP437 (no UTF-8 flag): all 128 high bytes. The content is the
    # name as UTF-8, which is what readers must convert it to.
    cp = build([("x" * len(CP437_NAME), CP437_NAME.decode("cp437").encode("utf-8"))], zipfile.ZIP_STORED)
    cp = bytearray(cp)
    cp[30:30 + len(CP437_NAME)] = CP437_NAME
    c0 = cd_offset(bytes(cp))
    cp[c0 + 46:c0 + 46 + len(CP437_NAME)] = CP437_NAME
    save(out / "cp437.zip", bytes(cp))

    # ZIP64 everywhere Python allows: local and central extra fields (sizes,
    # and offsets after the first entry), ZIP64 end record and locator, and
    # 0xFFFF/0xFFFFFFFF in the end record.
    with always_zip64():
        z64 = build(FILES, zipfile.ZIP_DEFLATED, comment=b"zip64 fixture", force_zip64=True)
    save(out / "zip64.zip", z64)
    save(out / "zip64_prefixed.zip", b"#!/bin/sh\nexit 0\n" + z64)

    # Zip slip: unsafe names next to safe ones.
    save(out / "zipslip.zip", build([
        ("ok.txt", HELLO),
        ("dir\\win.txt", HELLO),                # backslash separator: safe, extracts to dir/win.txt
        ("../evil.txt", HELLO),
        ("a/../../evil.txt", HELLO),
        ("/abs/evil.txt", HELLO),
        ("C:/evil.txt", HELLO),
        ("C:evil.txt", HELLO),
        ("..\\evil.txt", HELLO),
        ("sub\\..\\..\\evil.txt", HELLO),
        ("stream.txt:hidden", HELLO),             # NTFS alternate data stream
        ("ctrl\x01.txt", HELLO),
    ], zipfile.ZIP_STORED))

    # --- Zstandard -------------------------------------------------------------
    zs = out / "zstd"
    zs.mkdir(exist_ok=True)
    P = zstd.CompressionParameter

    def frame(data, level, checksum=True, content_size=True, **params):
        opts = {P.checksum_flag: int(checksum), P.content_size_flag: int(content_size)}
        opts.update({getattr(P, k): v for k, v in params.items()})
        return zstd.compress(data, options={P.compression_level: level, **opts})

    # Method 93 entries as Python writes them (streamed: no content size).
    save(out / "zstd.zip", build([
        ("short.txt", SHORT, b"", 3),
        ("text_level1.txt", TEXT[:40_000], b"", 1),
        ("text_level19.txt", TEXT, b"", 19),
        ("random.bin", RANDOM[:5_000], b"", 3),
        ("repeat.bin", REPEAT, b"", 19),
        ("big.bin", BIG, b"", 7),
        ("empty.bin", b"", b"", 3),
    ], zipfile.ZIP_ZSTANDARD))
    # Small archive: the base for Zstandard fuzzing.
    save(out / "small_zstd.zip", build([
        ("a.txt", pseudo_text(60, 7), b"", 19),
        ("b.txt", SHORT, b"", 3),
    ], zipfile.ZIP_ZSTANDARD))
    # Raw frames. With a checksum the decoder verifies the content itself;
    # the others decode to data test/fixture_data.f90 can rebuild.
    save(zs / "text_level1.zst", frame(TEXT, 1))                   # 2 blocks, fast strategy
    save(zs / "text_level19.zst", frame(TEXT, 19))                 # optimal parser, repeat tables
    save(zs / "text_window10.zst", frame(TEXT[:30_000], 9, window_log=10))   # smallest window
    save(zs / "random.zst", frame(RANDOM[:20_000], 3))             # raw blocks
    save(zs / "repeat.zst", frame(REPEAT, 19))                     # RLE blocks
    save(zs / "big_no_size.zst", frame(BIG, 5, checksum=False, content_size=False))
    skippable = struct.pack("<II", 0x184D2A5E, 5) + b"skip!"
    save(zs / "multi.zst", frame(HELLO, 3) + skippable + frame(BINARY, 19, checksum=False) + frame(b"", 3))
    tl1 = frame(TEXT[:3_000], 1)                                   # small base for the damaged frames
    save(bad / "zstd_bad_checksum.zst", tl1[:-1] + bytes([tl1[-1] ^ 1]))
    save(bad / "zstd_truncated.zst", tl1[: len(tl1) // 2])
    save(bad / "zstd_bad_magic.zst", b"\x29" + tl1[1:])
    save(bad / "zstd_reserved_bit.zst", tl1[:4] + bytes([tl1[4] | 0x08]) + tl1[5:])
    with_dict = bytearray(frame(HELLO, 3, content_size=False))
    with_dict[4] |= 0x01                       # dictionary ID flag: 1 byte, after the window descriptor
    save(bad / "zstd_dictionary.zst", bytes(with_dict[:6]) + b"\x07" + bytes(with_dict[6:]))
    # Window descriptor of 2**31 bytes (exponent 21 + 10), with no content size.
    save(bad / "zstd_huge_window.zst", struct.pack("<IBB", 0xFD2FB528, 0x00, 21 << 3) + b"\x01\x00\x00")
    # Zstandard entry declaring a size no frame can reach from its data.
    zsmall = build([("b.txt", SHORT)], zipfile.ZIP_ZSTANDARD)
    zc = cd_offset(zsmall)
    save(bad / "zstd_impossible_ratio.zip",
         patch(patch(zsmall, zc + 24, "<I", 0x7FFFFFF0), 22, "<I", 0x7FFFFFF0))

    # --- malformed archives ---------------------------------------------------
    # Built from a small archive so the committed files stay tiny.
    stored = build([("hello.txt", HELLO), ("dir/binary.bin", BINARY)], zipfile.ZIP_STORED)
    eocd = find_eocd(stored)
    cd = cd_offset(stored)
    _, data0 = first_lfh_data(stored)

    save(bad / "not_a_zip.zip", b"This is just a text file, not a ZIP archive.\n" * 3)
    save(bad / "too_short.zip", b"PK\x05\x06")
    save(bad / "truncated_eocd.zip", stored[:-30])                # EOCD cut in half
    save(bad / "truncated_data.zip", stored[: cd // 2])            # no central directory
    save(bad / "cd_offset_out_of_range.zip", patch(stored, eocd + 16, "<I", 0x7FFFFFF0))
    save(bad / "cd_size_too_big.zip", patch(stored, eocd + 12, "<I", 0x7FFFFFF0))
    save(bad / "too_many_entries.zip",
         patch(patch(stored, eocd + 8, "<H", 9000), eocd + 10, "<H", 9000))
    save(bad / "multi_disk.zip", patch(stored, eocd + 4, "<H", 1))
    # Name length in the first central header runs past the central directory.
    save(bad / "cd_name_overflow.zip", patch(stored, cd + 28, "<H", 0xFFFF))
    # First central header's local-header offset points past the CD.
    save(bad / "lfh_offset_out_of_range.zip", patch(stored, cd + 42, "<I", 0x7FFFFFF0))
    save(bad / "bad_local_signature.zip", patch(stored, 0, "<I", 0x12345678))
    # Local header names a different file than its central header.
    save(bad / "local_name_mismatch.zip", patch(stored, 30, "<B", ord("J")))
    # Compressed size in the central header runs the data into the CD.
    save(bad / "data_overlaps_cd.zip", patch(stored, cd + 20, "<I", cd))
    # Stored entry whose sizes disagree.
    save(bad / "stored_size_mismatch.zip",
         patch(patch(stored, cd + 24, "<I", len(HELLO) + 1), 22, "<I", len(HELLO) + 1))
    # One data byte changed: CRC must catch it.
    save(bad / "bad_crc.zip", patch(stored, data0, "<B", ord("J")))
    # Unknown compression method (99, AES) in both headers.
    save(bad / "unknown_method.zip", patch(patch(stored, 8, "<H", 99), cd + 10, "<H", 99))
    # Overlapping entries (the classic zip bomb): the central directory lists
    # the same local file twice.
    one = build([("a.txt", HELLO)], zipfile.ZIP_STORED)
    e1 = find_eocd(one)
    c1 = cd_offset(one)
    cdrec = one[c1:e1]
    dup = one[:e1] + cdrec + one[e1:]
    e2 = e1 + len(cdrec)
    dup = patch(patch(dup, e2 + 8, "<H", 2), e2 + 10, "<H", 2)
    dup = patch(dup, e2 + 12, "<I", 2 * len(cdrec))
    save(bad / "overlapping_entries.zip", dup)
    # Deflated entry declaring a size deflate cannot produce from its data.
    small = build([("b.txt", SHORT)], zipfile.ZIP_DEFLATED)
    sc = cd_offset(small)
    save(bad / "impossible_ratio.zip",
         patch(patch(small, sc + 24, "<I", 0x7FFFFFF0), 22, "<I", 0x7FFFFFF0))
    # Deflated entry with corrupt compressed data (block type 3 = invalid).
    _, d0 = first_lfh_data(small)
    save(bad / "bad_deflate_data.zip", patch(small, d0, "<B", 0x07))

    # --- malformed ZIP64 -------------------------------------------------------
    with always_zip64():
        z = build([("hello.txt", HELLO), ("dir/binary.bin", BINARY)], zipfile.ZIP_STORED, force_zip64=True)
    ze = find_eocd(z)
    loc = ze - 20
    rec = struct.unpack_from("<Q", z, loc + 8)[0]          # ZIP64 end record offset
    zc = z.index(b"PK\x01\x02")                            # first central header
    save(bad / "zip64_bad_record_signature.zip", patch(z, rec, "<I", 0x12345678))
    save(bad / "zip64_bad_record_size.zip", patch(z, rec + 4, "<Q", 1000))
    save(bad / "zip64_multi_disk.zip", patch(z, loc + 16, "<I", 2))
    save(bad / "zip64_huge_count.zip",
         patch(patch(z, rec + 24, "<Q", 1 << 40), rec + 32, "<Q", 1 << 40))
    save(bad / "zip64_value_out_of_range.zip", patch(z, rec + 40, "<Q", 1 << 63))
    # Central header says "see ZIP64 extra" but has no extra field.
    save(bad / "zip64_missing_extra.zip", patch(stored, cd + 24, "<I", 0xFFFFFFFF))
    # ZIP64 extra field claims 8 bytes, but the header needs two values.
    n_name = struct.unpack_from("<H", z, zc + 28)[0]
    save(bad / "zip64_short_extra.zip", patch(z, zc + 46 + n_name + 2, "<H", 8))
    # Local header's ZIP64 size disagrees with the central directory.
    ln = struct.unpack_from("<H", z, 26)[0]
    save(bad / "zip64_local_mismatch.zip", patch(z, 30 + ln + 4, "<Q", len(HELLO) + 1))


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
