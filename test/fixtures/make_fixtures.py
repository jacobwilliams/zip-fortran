"""Generate the ZIP fixtures used by the zip-fortran test suite.

Usage:  pixi run -e py fixtures      (or: python make_fixtures.py OUTDIR)

Valid archives are written with Python's zipfile module, which is the
interoperability reference. Malformed archives are made by patching bytes of a
valid one, so each exercises one specific check.

The output is deterministic (fixed timestamps, attributes and creator OS) and
is committed, so the Fortran tests never need Python. The file contents here
must stay in sync with test/fixture_data.f90.
"""

import io
import struct
import sys
import zipfile
from pathlib import Path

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


def build(entries, compress, comment=b"", fp=None):
    """entries: list of (name, data[, entry_comment]). Returns bytes."""
    buf = fp if fp is not None else io.BytesIO()
    with zipfile.ZipFile(buf, "w") as zf:
        for e in entries:
            name, data = e[0], e[1]
            ecomment = e[2] if len(e) > 2 else b""
            zf.writestr(info(name, compress, ecomment), b"" if data is None else data)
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


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    main(sys.argv[1])
