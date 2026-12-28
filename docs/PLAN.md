# zip-fortran: Implementation Plan

A library for reading and writing ZIP archives, written in pure modern Fortran
(Fortran 2018). It builds with [fpm](https://fpm.fortran-lang.org), and the
development environment and toolchain come from [pixi](https://pixi.sh)
(gfortran 16.2, fpm 0.14).

## Goals

- **Read** ZIP archives: list entries, test their integrity, and extract to a file, a string or a byte array.
- **Write** new archives: add entries from a file, a string or a byte array.
- **Extract** single entries or all entries, either leaving them in the archive or removing them from it afterwards.
- **Modify** existing archives: add, remove and rename entries.
- **Pure Fortran.** No zlib, no C source code. The compression codecs are written in Fortran. The C library is called only for the two things standard Fortran cannot do (see design decision 3).
- **Cross-platform:** Linux, macOS (x86-64 and arm64) and Windows, with identical behavior on each.
- **License:** BSD-3-Clause.
- **Efficient:** data is streamed in chunks, so large entries never have to fit in memory.
- **Robust:** malformed or hostile archives return an error and never crash the calling program.

## Non-goals (v1)

- Encryption (ZipCrypto or AES)
- Compression methods other than 0 (stored), 8 (deflate) and 93 (Zstandard, added after v0.1.0). Others are detected and reported as unsupported.
- Archives split across multiple disks or files
- Preserving Unix permissions or extended attributes
- Adding a whole directory recursively. Standard Fortran cannot list a directory's contents, so this is a candidate for v2 using C-library calls.

## Other archive formats

Only ZIP is read and written as an archive: `zip_archive%open` reports anything else as `ZIP_ERR_NOT_ZIP`. Where other formats stand, and what each would take:

| Format | State | What it would take |
|---|---|---|
| `.zst` | Supported in memory | A `.zst` file is a sequence of Zstandard frames. `zstd_compress_bytes` writes one standard frame (content size, optional XXH64), and `zstd_decompress_bytes` reads any number of frames, skips skippable frames and checks checksums; the output works with the `zstd` tool and libzstd. Missing: file-to-file helpers, and `.zst` in `zipf`. |
| `.gz` | Not supported; the cheapest to add | A gzip file ([RFC 1952](https://www.rfc-editor.org/rfc/rfc1952)) is a 10-byte header, raw deflate, then CRC-32 and the size modulo 2³². `deflate_bytes`, `inflate_bytes` and `crc32_update` do the work, so a writer is about 30 lines (`gzip_compress_bytes`). A reader (`gzip_decompress_bytes`) must also skip the optional header fields (FEXTRA, FNAME, FCOMMENT, FHCRC) and read several concatenated members. Test against Python's `gzip`. fortzip has the same routines. |
| `.tar` | Not supported | Not compression: a 512-byte header before each file's data, padded to 512 bytes. Writing is simple; reading must handle ustar, GNU long names and pax headers. Adding a directory needs a directory listing, which standard Fortran cannot do (as for `add_file`, see Non-goals). `.tar.gz` and `.tar.zst` would combine it with gzip or Zstandard. |
| `.7z` | Not supported; a large job | Its own container, LZMA/LZMA2 (usually with BCJ filters for executables), often AES encryption. No licensing problem (LZMA is public domain), but about as much work as the Zstandard port. |
| `.rar` | Not supported; extraction only, if ever | A proprietary format (RARLAB), unrelated to ZIP. RARLAB publishes the UnRAR source under a freeware license that allows using it "in any software to handle RAR archives", but not to build a RAR-compatible archiver or to re-create the RAR compression algorithm. A port of it would therefore be extraction-only and must carry that license paragraph. Open tools (7-Zip, libarchive, RustyRAR through the `unrar` crate, which bundles RARLAB's C++ source) extract RAR this way; creating RAR needs RARLAB's own `rar`/`Rar.exe`. A large job: RAR 2.9, 3.x and 5.x use different methods, plus filters and encryption. |

## Current state

- The pixi env (`pixi.toml`, `pixi.lock`) provides gfortran and fpm for linux-64, osx-64, osx-arm64 and win-64.
- **Phases 0 to 6 are done** (v0.1.0). The project builds and tests with `pixi run test` and `pixi run test-release`. CI runs on Linux, macOS (arm64 and Intel) and Windows. The license is BSD-3-Clause.
- Archives with stored and deflated entries can be opened, listed, tested, and extracted to a file, a directory (single entries or all of them), a string or a byte array.
- New archives can be written (mode `'w'`) from files, strings, byte arrays and directory entries, at compression levels 0–9. Python's `zipfile` and Info-ZIP `unzip` read them, and the compressed output is slightly smaller than zlib's at every level.
- Existing archives can be modified (mode `'a'`): entries can be added, removed, renamed, or extracted and removed, and the changes committed safely.
- Long operations report their progress to a caller's object and can be cancelled (design decision 8, Phase 8).
- ZIP64 is read and written: entries and archives over 4 GiB, and more than 65,535 entries. The writer uses it only where needed, unless `open(..., force_zip64=.true.)`.
- The `zipf` command-line tool lists, tests, extracts, prints, creates, adds to, deletes from and renames in archives. API docs build with FORD (`pixi run -e docs docs`). The README has usage examples, and `pixi run -e py bench` measures speed against zlib, libzstd, Info-ZIP and fortzip.
- **Zstandard** (ZIP method 93) is read and written, after v0.1.0: a decoder for any frame the reference produces (except dictionaries), and an encoder for levels 1–19 ported from the reference implementation, whose output is within about 1% of libzstd's. `add_file`, `add_string` and `add_bytes` take `method=zip_method_zstd`, and `zipf c|a --zstd -N`. Python 3.14's `zipfile` reads our archives and we read its.
- **Note:** fpm leaves out library modules that nothing `use`s. If the library ends up empty, macOS `ar` fails with "no archive members specified". The `zipf` app uses the library, so this no longer happens.

## Design decisions

### 1. Pure Fortran codecs
We write CRC-32, DEFLATE decompression (inflate) and DEFLATE compression ourselves. Methods 0 and 8 cover nearly every real ZIP file.

Zstandard (method 93) was added later, ported from the reference implementation (https://github.com/facebook/zstd, BSD license, kept in `LICENSE-zstd`). Its format is the same as a standalone `.zst` frame, so the codec works on plain streams too. Brotli was considered first. It has no ZIP method number, so archives using it would open in no other tool, and it ships a 120 KiB static dictionary, so it was rejected. Zstandard has a registered method, Python 3.14 writes it, and it compresses better than deflate at about the same write speed.

### 2. Byte-level I/O
- Files are opened with `access='stream', form='unformatted'` and read into `integer(int8)` buffers.
- Positions are `integer(int64)`, using `pos=`.
- Little-endian fields are decoded with explicit `shiftl`/`iand`, not `transfer`, so the code doesn't depend on the CPU's byte order.
- Unsigned 32-bit fields are held in `int64`. ZIP64 64-bit sizes are held in `int64`, which limits sizes to 2^63 − 1 bytes.

### 3. OS operations
**Rule:** call C only when standard Fortran has no way to do the job. Everything else uses Fortran:

| Operation | How |
|---|---|
| Read and write bytes, seek | `open(access='stream')`, `read`/`write` with `pos=` |
| File exists, file size | `inquire(file=..., exist=..., size=...)` |
| Delete a file | `open` + `close(status='delete')` |
| Copy a file | Stream read/write in chunks |
| Current time (for entry timestamps) | `date_and_time` |
| Path separator | Always `/` (see below) |
| **Rename a file** | **C `rename`** (`iso_c_binding`). Standard Fortran has no rename, and copying then deleting can't replace a file safely. |
| **Create a directory** | **C `mkdir`**. Standard Fortran cannot create directories. `execute_command_line('mkdir ...')` depends on the shell, quoting and the platform, so it is not robust enough. |

That is the complete list of C calls: `rename` and `mkdir`, both declared in a single module, `zip_os`. There is no C source code and no preprocessor.

**Cross-platform details:**
- **No compile-time OS detection.** Phase 0 showed it can't be done reliably:
  - gfortran's preprocessor defines no OS macros (`_WIN32`, `__APPLE__`, `__linux__`).
  - fpm `[features]` can add an OS-specific `-D` flag, but fpm drops it when zip-fortran is built as **another package's dependency**.

  So every source file is plain `.f90`, and the same code is compiled everywhere.
- `mkdir` is bound with the POSIX signature `int mkdir(const char*, mode_t)` on every platform. On Windows, MinGW's `mkdir` is a 1-argument alias for `_mkdir`. Under the x64 and ARM64 register calling conventions, the extra `mode` argument is ignored. Windows CI checks this.
- **Replacing a file** (`zip_replace_file`):
  - C `rename` replaces an existing file on POSIX, atomically, so that is tried first.
  - Where it fails because the destination exists (Windows), the fallback is:
    1. rename the original to a backup name (`.zip-fortran-bak`)
    2. rename the temp file to the original name
    3. delete the backup in Fortran

    If step 2 fails, the backup is renamed back. At no point is the original lost.
- **Path separator:** the library always builds local paths with `/`, which the Windows C runtime and gfortran accept. Paths given by the caller are used as they are. When checking entry names (zip slip), the same rules apply **on every platform**, so an archive extracts the same way everywhere:
  - `\` is treated as a separator.
  - Absolute paths, drive letters, `..` components, `:` (which would create an NTFS alternate data stream) and control characters are rejected. Entry names inside the archive always use `/`, as the format requires.
- **Timestamps:** standard Fortran cannot read a file's modification time, and that is not worth a C call. Added entries get the current time from `date_and_time`, unless the caller passes `mtime=` explicitly.

### 4. Error handling
- Every public routine takes optional `stat` and `errmsg` arguments, following the convention of Fortran intrinsics.
- A `zip_error` type carries an error code and a message.
- The most recent error is also kept in the archive object (`z%last_error()`), so a caller who leaves out `stat` can still find out what went wrong.
- The library never calls `stop` or `error stop`.

### 5. Streaming
- Opening an archive reads only the central directory (the index at the end of the file). Entry data is read when it is requested.
- Extracting to a file or adding from one streams in 64 KiB chunks. Inflate keeps a 32 KiB sliding window, as DEFLATE requires.
- Extracting to a string or byte array is a convenience layer on top of the streaming code.
- Names are looked up through a hash map built when the archive opens.

### 6. Writing entries
- Mode `'w'` writes to `<archive>.zip-fortran-tmp`. `close` writes the central directory and end record, then the temp file replaces the target. `close(discard=.true.)` deletes the temp file and leaves any existing archive untouched.
- Each entry's data is streamed first, at a known offset after its local header; then the header is written in front of it with the CRC and sizes filled in. No data descriptors (general-purpose bit 3) are written. Reading still supports them, since other zip tools produce them.
- If deflate doesn't make an entry smaller, the source is rewound and the entry is stored instead. Level 0 means method 0 (stored), not deflate's stored blocks.
- A failed entry leaves the write position where it was, so the next entry overwrites it. Standard Fortran can't truncate a file, so if anything was written past the final end of the archive, `close` copies the good prefix to a fresh file.
- Entries record "made by Unix", with modes 0644 for files and 0755 for directories. The UTF-8 flag is set when a name has any non-ASCII byte.
- Names are normalized and checked with the same rules as extraction: `\` becomes `/`, `.` and empty parts are dropped, and `..`, absolute paths, drive letters and control characters are refused. Duplicate names are refused.
- **ZIP64 when needed:**
  - **Central header:** a ZIP64 extra field holds whichever of the sizes and the local header offset is 4 GiB or more. With `force_zip64`, it holds all three.
  - **End of archive:** a ZIP64 end record and locator are written for 65,535 entries or more, or a central directory size or offset of 4 GiB or more. Fields that don't fit in the ordinary end record are set to their maximum.
  - **Local header:** its size must be fixed before the data is written, so it carries ZIP64 sizes when the input is within 4 MiB of 4 GiB. That margin is safe because deflate output is never more than 0.1% larger than its input. Input sizes are always known, since they come from a file or an array. These entries are version 4.5.

### 7. Modifying archives
- **Mode `'a'`** opens an existing archive for reading and editing. On a missing file it creates one, like Python.
- **Edits are applied at commit:**
  - Removing, renaming, and extracting with `remove=.true.` change the in-memory entry list at once. `count`, `find` and indices reflect them, and indices after a removed entry shift down.
  - Added entries are compressed into a staging file, `<archive>.zip-fortran-new`. They can be read, renamed or removed before commit, like any other entry.
- **Committing** (`close`, or `commit()` to keep the archive open):
  - Writes a complete new archive, `<archive>.zip-fortran-tmp`.
  - Each kept entry gets a fresh local header (its current name, no data descriptor, no local extra field), followed by its compressed data copied byte for byte. Nothing is recompressed.
  - Central extra fields, entry comments (as raw bytes), attributes and timestamps are kept. Bytes before the archive, such as a self-extractor stub, are not.
  - The new file then replaces the original (design decision 3).
- **Failures:**
  - A failure before the replacement leaves the original untouched and deletes the temp file.
  - After a failed `commit()`, the edits are still pending. After a failed `close`, the archive is closed.
  - `close(discard=.true.)` drops all edits.
- **Rejected alternative:** appending by overwriting the old central directory in place. A failure part-way would destroy the archive, which breaks the guarantee above. So appending costs one raw copy of the archive, like removing or renaming.
- **Checked once:** each entry's local header is checked the first time its data is needed, and the data's position is remembered. That is how a renamed entry can still be read, and copied, before commit.

### 8. Progress and cancellation
Long operations (extracting or testing a large archive, adding a large file, committing a rewrite) give no feedback until they return, and cannot be stopped. A GUI needs both: a progress bar that moves within a large entry, and a Cancel button that works. So does a command-line tool showing progress.

- **An object, not a procedure pointer.** The caller extends the abstract type `zip_progress` (module `zip_monitor`) and gives it an `update` procedure; its own components hold whatever it needs (a widget handle, a flag set by a Cancel button, a log unit). That is the same pattern as `byte_source`/`byte_sink`, and avoids passing context through `class(*)`.
  ```fortran
  subroutine update(self, name, done, total, cancel)
      class(zip_progress), intent(inout) :: self
      character(len=*), intent(in) :: name     ! entry being processed ('' if none)
      integer(int64), intent(in) :: done       ! bytes processed so far in this operation
      integer(int64), intent(in) :: total      ! bytes the whole operation processes
      logical, intent(inout) :: cancel         ! .false. on entry; .true. stops the operation
  ```
- **Set once on the archive:** `call z%set_progress(p)`, and `call z%set_progress()` to stop. Like the limits, it stays set across `open` and `close`, so it also covers the rewrite that `close` does in mode `'a'`. The archive keeps a pointer, so `p` needs the `target` attribute and must outlive its use. A per-call `progress=` argument was the alternative: it would add an argument to eight procedures, and `close` would need it too.
- **What is reported:**
  - `extract`, `extract_all`, `test`: uncompressed bytes, out of the sum of the entries' sizes.
  - `add_file`, `add_string`, `add_bytes`: uncompressed bytes read, out of the input's size.
  - `commit`, and `close` in mode `'a'`: compressed bytes copied into the new archive, out of their sum.
  - One report when each entry starts (with its name), then one per piece of data, about every 64 KiB. `done` never goes backwards, also when an entry that compression did not shrink is read a second time to be stored, and a successful operation's last report has `done == total`.
  - Not reported: `open` (it reads only the central directory), `add_dir`, the end of writing in mode `'w'` (the central directory), and the in-memory `*_bytes` routines (no archive).
- **Cancelling:** setting `cancel` stops the operation with the new error code `ZIP_ERR_CANCELLED`, through the same paths as any other failure, so the guarantees hold: no partial output file, an added entry is left out (the archive stays usable), a cancelled commit leaves the original unchanged with the edits still pending, and `extract_all` keeps the files written before (with `remove=.true.`, only those entries are removed). After cancelling, `update` is not called again by that operation.
- **Threads:** `update` runs on the thread that called the operation. A GUI runs the operation in a worker thread and passes reports to the window through its own means (signals in Qt); the Cancel button sets a flag that `update` reads.

## Module layout

| Module (`src/`) | Responsibility |
|---|---|
| `zip_kinds` | Integer kinds, format constants and record signatures |
| `zip_errors` | Error codes, `zip_error` type, message helpers |
| `zip_bytes` | Little-endian get/put, byte/string conversion, positioned file reads (`read_at`) |
| `zip_crc32` | CRC-32: the Chorba method for pieces of 512 bytes or more, slicing-by-16 tables for shorter ones |
| `zip_stream` | Abstract `byte_source`/`byte_sink`, with file and memory implementations (including `array_source`, which reads the caller's array in place); codecs use these and know nothing about archives |
| `zip_codecs` | Whole arrays in memory: `zstd_compress_bytes`, `zstd_decompress_bytes`, `deflate_bytes`, `inflate_bytes`; output allocated once at its final size when known |
| `zip_inflate` | Streaming DEFLATE decoder (RFC 1951) with fast lookup tables, bounds-checked |
| `zip_huffman` | DEFLATE tables shared by both codecs; length-limited Huffman code construction |
| `zip_deflate` | LZ77 with hash chains (4-byte multiplicative hash, zlib's level table, greedy or lazy matching), stored, fixed or dynamic blocks, levels 0–9 |
| `zip_xxhash64` | XXH64, for Zstandard's content checksum, with no 64-bit overflow (standard Fortran has no wrap-around arithmetic) |
| `zip_zstd_tables` | Zstandard constants: block and window limits, literal-length, match-length and offset code tables, predefined distributions |
| `zip_fse` | Finite State Entropy (tANS) tables: read and write normalized counts, normalize a histogram, build decoding and encoding tables |
| `zip_zstd_decode` | Streaming Zstandard decoder (RFC 8878): frames, skippable frames, raw, RLE and compressed blocks, Huffman literals, FSE sequences, checksum |
| `zip_zstd_match` | Zstandard level parameters (the reference's tables), the window and its hash tables, sequence storage, the `fast`, `dfast`, `greedy`, `lazy` and `lazy2` parsers, and their match finders: the row match finder, or hash chains for windows of 16 KiB or less |
| `zip_zstd_opt` | Optimal parser for levels 16–19 (`btopt`, `btultra`, `btultra2`): binary-tree match finder and price model |
| `zip_zstd_split` | Block pre-splitting where the data's statistics change (byte-pair fingerprints of 8 KiB chunks) |
| `zip_zstd_encode` | Zstandard frame writer: blocks, Huffman literals (1 or 4 streams, new or repeated table), FSE sequence tables chosen by cost, raw/RLE fallback |
| `zip_format` | Local header, central directory, end-of-archive and ZIP64 records: parse and serialize |
| `zip_path` | Name normalization, UTF-8 flag (bit 11) and CP437 names, zip-slip checks |
| `zip_os` | The only C bindings (`rename`, `mkdir`); file delete, copy, exists and size in Fortran; safe archive replacement; temp file names |
| `zip_monitor` | The abstract `zip_progress` type that receives progress reports and can cancel (design decision 8) |
| `zip_archives` | The `zip_archive` and `zip_entry` types: the main API |
| `zip_fortran` | Public module that re-exports the user-facing API |

**Command-line tool:** `app/zipf.f90`, with the commands `zipf l|t|x|p|c|a|d|r ARCHIVE [args]`
(list, test, extract, print, create, add, delete, rename). It is useful in its own right, and
`check_interop.py` tests it. It exits with status 1 on errors and 2 on usage errors.

## Public API (draft)

```fortran
use zip_fortran
type(zip_archive) :: z
type(zip_entry)   :: e
character(len=:), allocatable :: txt
integer(int8), allocatable :: bytes(:)
integer :: i, ist
character(len=256) :: msg

! open: mode = 'r' (read), 'w' (create/overwrite), 'a' (modify)
call z%open('data.zip', mode='r', stat=ist, errmsg=msg)
call z%open('new.zip', mode='w', force_zip64=.true.)   ! ZIP64 records even when not needed (done)

! inspect
do i = 1, z%count()
   call z%get_entry(i, e)  ! e%name, e%size, e%csize, e%crc, e%method, e%mtime, e%is_dir, e%comment
end do
if (z%has_entry('dir/a.txt')) ...       ! or: i = z%find('dir/a.txt'), 0 if absent

! extract: the entry stays in the archive by default
call z%extract('dir/a.txt', to_file='out/a.txt', stat=ist)
call z%extract('dir/a.txt', to_string=txt, stat=ist)
call z%extract('dir/a.txt', to_bytes=bytes, stat=ist)
call z%extract('dir/a.txt', to_dir='out', stat=ist)        ! writes out/dir/a.txt
call z%extract_all('outdir', stat=ist)
call z%set_limits(max_entry_size=..., max_total_size=...)  ! optional safety limits

! extract and remove from the archive (needs mode='a')
call z%extract('dir/a.txt', to_file='out/a.txt', remove=.true., stat=ist)
call z%extract_all('outdir', remove=.true., stat=ist)   ! empties the archive

call z%test(stat=ist)   ! check every entry's CRC

! progress reports and cancellation (design decision 8); p extends zip_progress
call z%set_progress(p)   ! p needs the target attribute (done)
call z%set_progress()    ! stop reporting

! write / modify
call z%add_file('local.dat', as='data/local.dat', level=6, stat=ist)
call z%add_file('log.txt', mtime=t, stat=ist)  ! optional explicit timestamp (zip_datetime)
call z%add_string('notes.txt', 'hello'//new_line('a'), stat=ist)
call z%add_bytes('blob.bin', bytes, level=0, stat=ist)
call z%add_dir('empty_dir/', stat=ist)
call z%remove('old.txt', stat=ist)
call z%rename('a.txt', 'b.txt', stat=ist)
call z%set_comment('archive comment')

! close: in 'w'/'a' modes this writes the central directory and commits edits
call z%commit(stat=ist)   ! optional: apply edits now and keep the archive open (done)
call z%close(stat=ist)
call z%close(discard=.true.)   ! mode 'w': abandon the new archive (done)
```

Options:
- **Safety limits** (done): `set_limits(max_entry_size, max_total_size)`. They default to unlimited and stay set across open and close.
- **Compression level** (done): `level=` on `add_file`, `add_string` and `add_bytes`; 0 stores, 1–9 deflate, default 6.
- **Unsafe paths:** never allowed when extracting to a directory. To write an entry somewhere of your choosing, use `to_file`.
- **Overwriting:** extraction replaces existing files, but only after the new data is complete and verified.

## Robustness and security

- **Bounds:** every offset and length is checked against the file size before it is used. Records that point outside the file, overlap each other, or have unreasonable counts or name lengths are rejected.
- **Integrity:**
  - the CRC-32 is checked after every extraction
  - the output size must match the declared size
  - the local header must match the central directory entry it belongs to
- **Zip bombs:**
  - **Overlapping entries** (the classic "overlapping files" bomb) are rejected when the archive is opened.
  - **Declared size:** output must equal the declared size exactly, and decompression stops as soon as it exceeds it.
  - **Impossible sizes:** a declared size larger than deflate could possibly produce from the compressed size is rejected before any work starts. Deflate's maximum is 1032:1.
  - **Size limits:** optional, set with `set_limits`.
  - **Memory buffers** grow with the actual output, not with the size a header claims.
  - A separate "maximum compression ratio" limit was dropped. Deflate can't exceed 1032:1, so a ratio limit would only reject legitimate data such as long runs of one byte.
- **Zip slip:** when extracting to a directory, entry names with `..` components, absolute paths, drive letters, `:` or control characters are refused (`ZIP_ERR_UNSAFE_PATH`). `extract_all` checks every name, and the total size, before writing anything.
- **Inflate safety:** invalid Huffman codes, back-references that reach before the start of the output, and over-long streams are reported as errors.
- **Safe edits:** archives are modified through a temp file plus the backup-and-rename sequence (design decisions 3 and 7). This works the same way on Windows, where `rename` won't overwrite an existing file.
- **Extract with removal:** an entry is only removed after its extraction succeeded and its CRC checked out. If extraction fails, the entry stays in the archive.
- **Fuzzing:** truncated and bit-flipped archives must produce an error and never crash.

## Testing

### Tooling
- **Test framework:** [test-drive](https://github.com/fortran-lang/test-drive), as an fpm `[dev-dependencies]` entry only, so library users don't get it.
- **Python:** the pixi `py` environment adds Python, whose standard `zipfile` module generates fixtures and checks interoperability. The generator is `test/fixtures/make_fixtures.py`. Its output is committed, so `pixi run test` doesn't need Python.
- **Debug flags:** `-fcheck=all -Wall -Wextra -std=f2018 -g -fbacktrace`.

### pixi tasks

| Task | Command / purpose |
|---|---|
| `build` | `fpm build` |
| `test` | `fpm test` with debug flags |
| `test-release` | `fpm test --profile release` |
| `fixtures` | Regenerate the fixture archives with Python (`pixi run -e py fixtures`) |
| `interop` | `pixi run -e py interop`: `example/interop_write.f90` writes an archive per deflate level, Zstandard archives at levels 1, 3, 9 and 19, a forced-ZIP64 archive and a 70,000-entry archive. `test/interop/check_interop.py` checks them with `zipfile` (and `unzip -t` if present, for deflate) and compares sizes with zlib (within 10%) and libzstd (within 3%). Python also writes archives (comments, extra field, data descriptors, ZIP64, Zstandard) that zip-fortran then modifies (remove, rename, extract and remove, add) and Python checks. Reading Python-written archives is covered by the committed fixtures |
| `interop-large` | `interop` plus a ZIP64 archive over 4 GiB, with an entry past the 4 GiB offset (about 4.5 GB of disk, about 30 s) |
| `test-large` | `test-release` plus the opt-in over-4-GiB ZIP64 round trip (`ZIP_LARGE_TESTS=1`; about 4.5 GB of disk, about 20 s) |
| `bench` | `pixi run -e py bench`: `example/bench.f90` times CRC-32, writing, testing and extracting a 40 MB corpus, and decompressing the entry's raw data in memory without the CRC (`inflate_bytes`, `zstd_decompress_bytes`; Python decodes the same bytes with `zlib` and `compression.zstd`), at deflate levels 1, 6 and 9 and Zstandard levels 1–19 (one write at levels 16–19). `test/bench/bench.py` builds the corpus in `build/tmp/bench` and compares the results with Python's zlib, `compression.zstd` and `zipfile`, and with Info-ZIP `zip`/`unzip` if present. `example/fortzip_bench`, an fpm project of its own (so zip-fortran does not depend on fortzip), times the same deflate operations with [fortzip](https://github.com/lazy-fortran/fortzip), pinned to a commit |
| `docs` | `pixi run -e docs docs`: FORD API documentation from `ford.md` into `build/doc` |

### Test suites (`test/`)
- **CRC-32:** known values (`"123456789"` gives `CBF43926`) and empty input.
- **Inflate:** RFC 1951 cases (stored, fixed and dynamic blocks), plus invalid streams.
- **Deflate round-trip:** random data, highly repetitive data, incompressible data, 0 bytes, 1 byte, and sizes near the window size, at every level from 0 to 9.
- **Zstandard** (`test/test_zstd.f90`):
  - XXH64 vectors computed with the reference `xxhash.h`, and hashing in pieces.
  - The decoder on frames made by libzstd (committed under `test/fixtures/zstd/`): levels 1 and 19, the smallest window, raw and RLE blocks, no content size, several frames with a skippable one.
  - Damaged frames with their specific errors (checksum, magic, reserved bit, dictionary, huge window, truncation), every truncation, and every byte changed three ways.
  - Encoder round trips at every level on text, random and mixed data, short periods, 0–40 byte inputs, a stream of unknown size longer than the window buffer, and the content-size and level errors.
  - Archives: Python-written method-93 entries (`zstd.zip`), writing at levels 0–19, the stored fallback, method and level errors, and fuzzing of `small_zstd.zip`.
- **Format:** parsing and serializing each record type, including ZIP64 extra fields.
- **Reading committed fixtures:**
  - stored and deflated entries
  - empty archive and empty file
  - directories, UTF-8 names, archive and entry comments
  - data descriptors, ZIP64, many entries
- **Malformed archives:** truncated, bad signatures, bad offsets, bad CRC, path traversal, zip bombs.
- **Modify** (`test/test_modify.f90`, 16 tests):
  - **Edits:** append, remove, rename, extract with removal (single entries and all entries), and staged entries read, renamed and removed before commit.
  - **Sessions:** `commit()` keeping the archive open, mode `'a'` creating a missing file, wrong modes, `force_zip64`.
  - **Foreign archives:** fixtures written by Python (comments, data descriptors, CP437, ZIP64, deflate variety) survive a rewrite.
  - **Simulated failures:**
    - An entry whose local header is damaged can't be copied.
    - A directory is in the way of the temp file.
    - In both cases the original is unchanged byte for byte, and no temp files are left.
  - **Failed extraction:** the entry stays in the archive.
  - **Python:** archives modified by zip-fortran verify there too (see `interop`).
- **Progress** (`test/test_progress.f90`): a recorder extending `zip_progress` checks every report (`done` never decreasing nor over `total`, a constant `total`, the last report at `done == total`, the entry names) for `extract`, `extract_all`, `test`, `add_string`, `add_bytes`, `add_file` (deflate and Zstandard, including data stored after compression did not help, and an empty entry), `commit` and `close` in mode `'a'`, and none for `close` in mode `'w'` or after `set_progress()`. Cancelling at the start and part-way: no output or temporary file, nothing reported afterwards, the archive still usable; `extract_all` with `remove=.true.` removes only the entries written; a cancelled add leaves the entry out (deflate and Zstandard); a cancelled `commit` leaves the file unchanged byte for byte with the edits pending, and a cancelled `close` leaves it unchanged too.
- **OS layer:** mkdir (nested and already existing), replacing an existing archive, delete, copy. These run on all 3 operating systems in CI.
- **ZIP64:**
  - **Fixtures:** Python's `zipfile`, with its ZIP64 limits patched to zero, writes ZIP64 extra fields, the ZIP64 end record and locator into small archives (`zip64.zip`, and `zip64_prefixed.zip` for the self-extractor offset correction).
  - **Malformed:** 8 ZIP64 cases.
  - **Writing:** `force_zip64` round trips, and 70,000 entries (in the normal suite and in interop).
  - **Large files** (opt-in, not run in CI: `pixi run test-large`, `pixi run -e py interop-large`): stored and deflated entries over 4 GiB, and an entry at an offset past 4 GiB. A sparse input file avoids writing 4 GB of input.

### Continuous integration
A GitHub Actions matrix (ubuntu-latest, macos-latest, macos-15-intel, windows-latest) using
`prefix-dev/setup-pixi` runs `pixi run test`, `pixi run test-release` and `pixi run -e py interop` on every operating system.

## Phases

| # | Scope | Exit criteria |
|---|---|---|
| **0** ✅ | Setup: fix the build, compiler flags, pixi tasks, `.gitignore`, BSD-3-Clause `LICENSE`, test-drive, CI; first part of `zip_os` (the C bindings), so Windows CI proves they link | `pixi run test` passes on Linux, macOS and Windows CI |
| **1** ✅ | `zip_kinds`, `zip_errors`, `zip_bytes`, `zip_crc32`, `zip_format`, `zip_archives`; read-only access to **stored** entries; listing; malformed-archive and fuzz tests | Lists and extracts stored archives made by Python |
| **2** ✅ | `zip_stream`, `zip_inflate`; extract to file, directory, string or bytes; `extract_all`; `zip_path` (CP437, zip slip); safety limits; overlap check | Reads every fixture; malformed-archive suite and fuzzing never crash |
| **3** ✅ | Writer: stored entries first, then `zip_deflate` (fixed Huffman, then dynamic Huffman with lazy matching and levels) | Python `zipfile` reads all our output; compressed size within about 10% of zlib at the same level |
| **4** ✅ | ZIP64 read and write | Round-trip of an entry over 4 GB and of more than 65,535 entries |
| **5** ✅ | Modify: append mode, `remove`, `rename`, extract with `remove=.true.`, safe commit | Modify suite passes, including the simulated-failure test |
| **6** ✅ | Polish: `zipf` CLI, FORD API docs, README examples, benchmarks, tune hot loops | Documented and benchmarked; tag `v0.1.0` |
| **7** ✅ | Zstandard (method 93): XXH64, FSE, decoder, encoder levels 1–19 (fast to optimal parsing), block pre-splitting, archive and CLI support | Decodes every libzstd frame in the fixtures; Python's `zipfile` reads our output; sizes within 3% of libzstd (measured: within 0.5%) |
| **8** ✅ | Progress and cancellation (design decision 8): `zip_monitor` with the abstract `zip_progress`, `set_progress`, reports from extraction, testing, adding and committing, `ZIP_ERR_CANCELLED` | Reports reach `done == total`; cancelling at any point leaves no partial output and a usable archive; the original is unchanged after a cancelled commit |

Phases 2 and 3 are the bulk of the work and the riskiest: they are the
hand-written compression code. Build them test-first against the RFC 1951 cases and Python output.

## Performance targets

- Inflate throughput within 2–3× of zlib. Measured after Phase 6 tuning (`pixi run -e py bench`, 40 MB corpus, Apple M-series, `-O3`): reading and checking an archive takes about 0.85× the time of Python's zlib, at about 710–780 MB/s. Before tuning it was 2.2×.
- CRC-32 above 1 GB/s with table lookups at `-O3`. Measured: about 3 GB/s with slicing-by-8, about 6 GB/s with slicing-by-16, which made reading about 8% faster, and about 13 GB/s with the Chorba method, which made reading 6–8% faster again for deflate and 10–13% for Zstandard. zlib reaches about 30 GB/s with hardware CRC instructions, which standard Fortran can't use.
- Deflate within about 10% of zlib's compressed size. Measured: 0.5–1.6% *smaller* than zlib at levels 1, 6 and 9, since the 4-byte hash. Compression runs at 153, 55 and 30 MB/s at levels 1, 6 and 9: about zlib's speed at level 1 and about 1.6× faster at levels 6 and 9. Before tuning it took 1.45–1.8× zlib's time.
- Zstandard (Phase 7): sizes within 0.2% of libzstd's on the benchmark corpus at levels 2–12 and 16–19, 5% smaller at level 1, and 1.5–1.8% larger at levels 13–15 (`btlazy2` on hash chains). Writing runs at 447, 287, 50 and 2.5 MB/s at levels 1, 3, 9 and 19: 50–71% of libzstd's speed at levels 1–12, 62–89% at levels 16–19, and faster than libzstd at levels 13–15. Reading runs at 900–1130 MB/s: about 60% of libzstd's speed. The README has every level. Memory follows the level's window: up to 8 MiB of window, two buffers' worth, plus tables of up to 2^24 entries at level 19. Inputs of known size (always, in archives) shrink the window and tables to fit.
- Memory use stays fixed while streaming, regardless of entry size (buffers plus a 32 KiB window, or the compressor's hash tables).
- Any modification (adding, removing or renaming) costs one raw byte copy of the archive, with no recompression. Added data is written twice: once to the staging file, once into the new archive.

## Decisions log

| Topic | Decision |
|---|---|
| Moving files out of an archive | Means extraction: entries are either kept in the archive or removed from it (`remove=.true.`). No moving between archives. |
| C-library calls | Only where standard Fortran cannot do the job: `rename` and `mkdir`. Everything must work on Linux, macOS and Windows. |
| Preprocessor | None. OS macros aren't available from gfortran, and fpm drops OS-specific flags for dependencies (found in Phase 0). |
| Test framework | test-drive, as a dev-only dependency |
| License | BSD-3-Clause |
| Timestamps | Current time by default, or `mtime=` supplied by the caller. No C call to read a file's modification time. |
| Deflate design | zlib's, except the hash: hash chains, zlib's per-level parameters (level 1 follows 2 links, not 4), lazy matching from level 4, 16K-symbol blocks, each written stored, fixed or dynamic, whichever is smallest. Strings are hashed on 4 bytes with a multiplicative hash into 65,536 heads, instead of zlib's rolling 3-byte hash. Output is valid deflate but no longer byte-identical to zlib's |
| Incompressible entries | Stored, never larger than the input |
| ZIP64 | Automatic, only where needed (like Info-ZIP and Python); `force_zip64` for readers or tests that want it. The ZIP64 end record is looked for where the locator says, then where it must be if data was prepended. |
| Modifying archives | Always a full rewrite to a new file plus a safe replace, never in place, so a failure can't damage the original (Phase 5). Edits take effect in memory at once; added data is staged in a separate file. |
| Zstandard design | A port of the reference (its `dev` branch, version 1.6, November 2026): its level tables, strategies (`btlazy2` runs as `lazy2` on hash chains), the row match finder for `greedy` to `lazy2` (without its hash cache, which only serves prefetching), cost-based choice of FSE tables and Huffman repeat, and the block pre-splitter. Not ported: the post-splitter, long-distance matching, dictionaries, negative levels, levels 20–22, multithreading. Frames in archives carry the content size and no checksum (ZIP has its CRC-32) |
| Zstandard reading limits | Windows up to 128 MiB, the reference decoder's default; larger is `ZIP_ERR_UNSUPPORTED`. The declared size may be at most 32768 times the compressed size (a 128 KiB RLE block in 4 bytes), checked before extraction like deflate's 1032 |
| Central directory size | Read into memory whole, so limited to 2 GiB (over 30 million entries); larger is `ZIP_ERR_UNSUPPORTED` |

## References

- [PKWARE APPNOTE.TXT](https://pkware.cachefly.net/webdocs/casestudies/APPNOTE.TXT): the ZIP file format specification
- [RFC 1951](https://www.rfc-editor.org/rfc/rfc1951): DEFLATE compressed data format
- Mark Adler's `puff.c`: a small, readable reference inflate implementation
- Python `zipfile`: the interoperability reference
- [RFC 8878](https://www.rfc-editor.org/rfc/rfc8878): Zstandard compression and the `application/zstd` media type
- The Zstandard reference implementation, https://github.com/facebook/zstd (`lib/compress`, `lib/decompress`, `lib/common`), and its `doc/zstd_compression_format.md`
- The XXH64 specification, https://github.com/Cyan4973/xxHash/blob/dev/doc/xxhash_spec.md
- For other formats (not implemented): [RFC 1952](https://www.rfc-editor.org/rfc/rfc1952), the gzip file format; the POSIX `pax` specification, which defines the ustar and pax tar formats

## Implementation notes

Lessons from implementation that aren't obvious from the code:

- **`newunit=` returns negative unit numbers.** Never use the unit's sign to mean "open". Track it with a separate logical.
- **A module can't share a name with a type it defines.** The modules are plural (`zip_errors`, `zip_archives`) and the types singular (`zip_error`, `zip_archive`).
- **`-128_int8` doesn't compile.** It is a minus sign applied to `128_int8`, which overflows. Write `-127_int8 - 1_int8`.
- **Validate before allocating.** Sizes in headers are untrusted. An entry is fully checked (`prepare_entry`) before memory is allocated from its declared size or an output file is created.
- **Pure procedures and internal procedures:** an internal procedure of a `pure` routine can't modify its host's variables. `sort_index` isn't `pure` for that reason.
- **Codecs stream through abstract sources and sinks.** `inflate` takes a `class(byte_source)` and a `class(byte_sink)`. The archive's `entry_sink` checks size and CRC and routes the data to a file, memory or nowhere. There are no callbacks or resumable state machines, and tests can decode raw streams from memory.
- **Extraction writes `<dest>.zip-fortran-tmp`**, then replaces the destination only after the size and CRC check out.
- **Never pass one variable as both an `intent(in)` argument and an `intent(out)` allocatable.** The `intent(out)` deallocates it on entry, so the input is gone before it is read (found in `add_file`).
- **Python can write tiny ZIP64 fixtures:** set `zipfile.ZIP64_LIMIT` and `zipfile.ZIP_FILECOUNT_LIMIT` to 0, and write each entry with `open(..., 'w', force_zip64=True)`. Otherwise `writestr` refuses even empty entries.
- **gfortran's `-Winteger-division`** flags constant expressions like `max_u32 / 1024`. Write the resulting constant instead.
- **Fortran's `.and.` doesn't short-circuit.** `if (rm .and. .not. modifiable(self))` calls `modifiable` even when `rm` is false, and `if (err%ok() .and. f(x))` evaluates `f(x)` even when `x` was never set. Use nested `if`s whenever the second operand has side effects or needs the first to hold.
- **Standard Fortran can't remove a directory.** Tests that block a path with a directory leave it there, so they must still work when it already exists.
- **Fortran can't truncate a file.** When a failed or re-stored entry left bytes past the end, the writer copies the good prefix to a new file instead.
- **`achar(i)` is only defined for 0–127** and gfortran warns (`-Wsurprising`) above that. Build UTF-8 bytes with `char(i)`.
- **fpm examples need `[[example]]` entries** because `auto-examples` is off. Programs under `test/` would be run as tests, so the interop writer lives in `example/`.
- **The CRC-32 tables are compile-time constants.** They are built with elemental intrinsics in `parameter` definitions, so there is no lazy initialization and the module is thread-safe. Slicing-by-16 (16 tables, 16 KiB) runs at about 6 GB/s at `-O3`, twice the speed of slicing-by-8, against a target of 1 GB/s.
- **Pieces of 512 bytes or more use the Chorba method** ([arXiv 2412.16398](https://arxiv.org/abs/2412.16398), transcribed from zlib-ng's generic `crc32_chorba_small_nondestructive`). It needs no tables or carry-less multiply, only 64-bit shifts and XORs. It runs at about 13 GB/s against about 6 for slicing-by-16 at 64 KiB, 11.7 against 6.1 at 4 KiB, and 9.3 against 6.1 at 1 KiB; the two are equal at about 384 bytes. It assumes little-endian 64-bit loads, so big-endian machines always use the tables. Its buffer is explicit-shape: unit stride is what makes it fast (with a non-`contiguous` assumed-shape dummy it runs at 4 GB/s), and gfortran's `-fcheck=all` warns of an array temporary at every call to a `contiguous` dummy from an assumed-shape actual, even when nothing is copied.

- **No same-array slice copies or `where` in hot loops.** gfortran makes a temporary copy for `win(a:b) = win(c:d)` and for `where` on the same array, which made the deflate window slide, the hash-chain rebase and the inflate match copy several times slower. Plain `do` loops (which also give the byte-by-byte semantics an overlapping match copy needs) fixed it.
- **Hot-path details that mattered** (Phase 6): the deflate bit writer stores 4 bytes at a time; the match search is a module-level `pure` routine on contiguous arrays that checks the match's last bytes first; inflate decodes short literal/length codes inline and tests a local `failed` flag instead of calling `err%ok()` per symbol.
- **Second tuning round** (after v0.1.0), measured one change at a time:
  - Helped:
    - inflate refills its bit buffer 8 bytes at a time (`transfer` of an 8-byte slice compiles to one load), and only calls `need` when bits are short: about +9% read.
    - Distance codes use the inline fast table, and output bytes are converted inline: about +3%.
    - The match search compares 8 bytes at a time (XOR, then `trailz`): +3–4%.
    - Its loop needs only `cur > limit`: +5%.
    - Checking both end bytes with one 16-bit load: +10% at levels 6 and 9, but −6% at level 1. It was kept because level 6 is the default.
    - These changes leave the compressed output byte-for-byte identical.
    - Inflate's match copy moves 8 bytes at a time (an int64 `transfer` load and store) when the distance is at least 8: about +20% read, the biggest single gain. With d >= 8 every byte read was written earlier, so overlapping ranges still work. The last chunk may write up to 7 bytes past the match, into window slots holding the oldest data, which is neither unflushed nor within reach of a match. 16 bytes per step (two int64s, for d >= 16) was slower.
    - Short distances (d < 8) use the same 8-byte chunks. The output repeats with period d, so any multiple of d is an equally valid distance once enough bytes are written. The copy goes byte by byte for up to 7 bytes, then in chunks from dd, the first multiple of d that is at least 8. On run-heavy data (40 MB of zero padding and short repeating patterns) reading went from about 1050 to about 1880 MB/s, with no change on the benchmark data. Python's zlib reads that data at about 4400 MB/s. On data like this, CRC is about 35% of our time, and zlib does it in hardware.
    - **`transfer` of an array slice can compile to a `memcpy` call.** In the short-distance copy it did, and the calls took about 20% of the time. Copying through a fixed-size local array (`integer(int8) :: b8(8)`; `b8 = win(a:a+7)`; `win(b:b+7) = b8`) compiles to one load and one store, with no `transfer`. Using the same array in the bit-buffer refill made normal data about 10% slower, so the refill keeps `transfer`. Measure each site separately.
    - **Third round, write speed (zlib-identical output no longer required)**, each change measured alone:
      - The 16-bit end-byte check (`transfer` of a 2-byte slice) compiled to a `memcpy` call for every chain candidate, about 22% of level-1 time. Building the value from two bytes with shifts compiles to one load: +6–17% at every level, with identical output. This was also the cause of the earlier level-1 slowdown.
      - A 4-byte multiplicative hash (Knuth's constant, 65,536 heads) instead of zlib's rolling 3-byte hash: level 6 from 36 to 53 MB/s and level 9 from 19 to 30, and output 0.5–2% *smaller*, because chains hold fewer false candidates. Level 1 is about 2% slower. A 3-byte match is found only if the 4th byte matches too. The window has 8 bytes of padding, because the hash reads pos+3.
      - A window buffer of 8 × 32 KiB instead of 2 × 32 KiB: sliding (copying 32 KiB and rebasing 65,536 + 32,768 table entries) happens every 224 KiB instead of every 32 KiB. +8% at level 1, +7% at level 4, +3% at level 6, identical output.
      - Length and distance symbol tables, built once per call, instead of calls to `length_symbol`/`distance_symbol` in another module; each code goes out with its extra bits in one `put_bits` call: +2%.
      - Level 1 follows 2 chain links instead of 4: +7% on mixed data, output 0.5% larger but still 1.6% smaller than zlib's level 1.
      - No gain: skipping hash insertion inside level-1 matches (output 2% larger, no faster); writing `insert_string` out by hand at the call sites (within noise).
      - Possible later: level 6 with chain 64 is +21% faster, 0.4% larger on the benchmark data, but 0.9% larger than zlib's level 6 on run-heavy data. Chain 32 is +46% faster, 0.3% larger than zlib on mixed data. Not adopted, so every level stays at least as small as zlib's.
    - SIMD: gfortran already vectorizes the simple loops (window slide, stored-block copy, table setup) with 16-byte NEON vectors. The byte-by-byte match copy couldn't be vectorized because of the possible overlap, which is why chunking it paid off. CRC folding (PMULL/PCLMUL) and Huffman decoding are out of reach or inherently serial.
    - Inflate's combined table (as in zlib): literal/length and distance codes get a second fast table, `op`, whose entries pack kind, base value, extra-bit count and code length, so a length or distance takes one lookup and one mask: +3–4%. Asking for 48 bits at the top of every symbol (enough for a whole length/distance pair) made it 7% *slower*, because the out-of-line refill then ran after almost every literal. Asking for 15 bits per symbol, and topping up to 33 only for a pair, gives the gain.
  - Didn't help:
    - `-flto` and `-mcpu=native` (no gain or slightly slower).
    - Slicing-by-32 for CRC (about 40% slower than slicing-by-16: 32 table addresses don't fit in ARM64's registers, so the compiler spills to the stack).
  - The match search is about 85% of compression time, mostly the hash-chain walk itself, not the byte comparisons.
- **Zstandard lessons** (Phase 7):
  - **Assumed-shape dummies need `contiguous` in hot code.** Without it, `transfer(win(i:i+7), 0_int64)` on a `win(0:)` dummy made gfortran pack the slice into a heap temporary on every call: malloc, free and `internal_pack` took most of the time. Declaring the window (and hash tables) `contiguous` made levels 1–9 four to five times faster.
  - **The `transfer` + `memcpy` trap again.** Even on contiguous arrays, `transfer` of an 8-byte slice compiled to a `memcpy` call in the encoder's `read64` and the decoder's `load64`. Copying through a fixed `integer(int8) :: b8(8)` first gave one load: +28% at level 1, about +20% reading.
  - **Internal procedures in a big host are not inlined.** The bit writer as an internal procedure of `zstd_compress` kept its accumulator in the host's frame. As module-level `pure` procedures on a small `bit_writer` type, called from module-level loops (`huf_encode`, `seq_encode`), it stays in registers and flushes 8 bytes at a time: level 1 went from 161 to 303 MB/s.
  - **The decoder's sequence loop, the same way.** `execute_sequences` is a module-level procedure on contiguous arrays. While at least 145 bits remain (the most one sequence can use, plus 56), it loads 8 bytes into a container and reads the fields from it, reloading at most once more per sequence (as the reference's `BIT_reloadDStream`). It used to do one load per field: 9 per sequence. Near the start of the stream it falls back to `read_bits`, which detects an overrun. The literal and match copies are inline, and each table state is one 8-byte `seq_entry` (base, next state, bit counts) instead of four arrays. Reading went from 590–670 to 700–930 MB/s.
  - **Huffman literals, the same way again.** With the sequence loop fast, literal decoding was half of the time on level 1 archives (which have more literals). `huf_decode` and `huf_decode_4` are now module-level procedures on contiguous arrays, instead of internal procedures on the host's arrays. While all four streams of a literals section have at least 57 bits left, they are decoded in turns of four symbols each (one 8-byte load per turn; five since, see below), so the processor works on four independent streams at once, as in the reference; `huf_decode` finishes each stream with checks. Reading level 1 archives went from 690 to 1090 MB/s, levels 3–19 by 7–14%.
  - **Extracting to memory** (`to_bytes`, `to_string`) copied the data twice after decoding: while the buffer grew past the entry's size, then into the result. The memory sink now grows no further than the declared size (`expected`), so it ends exactly full and is handed over with `move_alloc`. That made extraction to memory 14–16% faster for Zstandard and 12% for deflate (40 MB entry). It still starts at 16 MiB at most, so that a header claiming a huge size cannot make it allocate that much before any data arrives.
  - **The row match finder** (levels 5–12, when the window is over 16 KiB) replaced the hash chains there, as in the reference. Each row of 16, 32 or 64 slots keeps its newest positions and a one-byte tag (8 more bits of the hash) for each; a search compares the row's tags and looks only at the matching positions, at most 2^search_log of them. The tags are compared four at a time in 32-bit pieces of 64-bit integers (the reference's non-SIMD code works on whole 64-bit words, whose arithmetic could overflow in Fortran). On the 40 MB benchmark corpus (best of 3, MB/s, chains → rows): level 5 164 → 152, 6 112 → 101, 7 81 → 87, 8 62 → 63, 9 54 → 59, 10 27 → 42, 11 16 → 31, 12 9 → 27. On a 17 MB binary file and on source text, rows are also faster at levels 5 and 6 (+5% to +45%), so levels 5–6 use them too, as in the reference. Sizes moved toward libzstd's (within 0.3% on every test file). The reference's hash cache and prefetching were not ported: loading the rows 8 positions ahead, as a stand-in for prefetching, made no difference. `ishftc` with a size argument is a library call in gfortran, so the row mask is rotated with two shifts.
  - **The `fast` and `dfast` loops of reference 1.5.** The parsers of levels 1–4 were ports of the older loops, one position at a time, with an internal `emit` procedure for each match. They now follow the reference's current loops: `fast` works on two adjacent positions at once, `dfast` hashes and loads the long-table entry of the next position while checking the current one, so the processor overlaps the hash-table loads of consecutive positions, and the step over data without matches grows every 128 (`fast`) or 256 (`dfast`) bytes. The match handling is inline after the search loop. Levels 1–4 went from 320, 290, 220 and 220 to 410, 350, 270 and 265 MB/s, and the output got 0.2–0.6% smaller on the corpus.
  - **Sequence codes and their counts in one pass.** `seq_codes` (in `zip_zstd_tables`, beside `ll_code` and `ml_code`, so they inline) computes the three codes of every sequence and counts them; `choose_table` used to count each kind again. The sequence bit stream is flushed once per sequence instead of twice, as in the reference on 64-bit machines (the state bits and the usual extra bits fit in 63). Together about +6% at levels 1–3. Copying short literal runs 8 bytes at a time instead of with an array assignment (a `memmove` call) made no measurable difference and was dropped.
  - **16-byte copies when decoding.** `execute_sequences` copies literals, and matches at distances of 16 or more, 16 bytes at a time (8 for distances 8–15): reading level 1 and 3 streams got 5–6% faster, level 19 about 1%. Tried at the same time and not kept: a branch-free candidate check in `block_fast`, as the reference's `cmov` variant (no change); a second bit container in `huf_encode`, as the reference's 1.5 loop (about +2% at level 1 only, within run-to-run noise); and decoding straight into the caller's array for `to_bytes`. Extracting to memory is about 13% slower than `test`, but only about 0.9 ms of that (40 MB) is the copy into the result; about 2 ms is page faults on the new array, which decoding in place would not avoid.
  - **Two-symbol Huffman decoding** (the reference's `HUF_decompress4X2`). A second table, built from the first, holds two symbols in an entry wherever both codes fit in the table's `hlog` bits, so one lookup often decodes two literals. As in the reference, `huf_select_x2` chooses between the two decoders with each new table from its timing model (the ratio of compressed to decoded literal size and the number of literals), and blocks that repeat the table keep the choice. The four streams then advance unevenly, so turns run only while every stream has room for two symbols per lookup (no stream can write into the next one's literals), and the one-symbol `huf_decode` finishes each stream with its checks. Turns are also five symbols (or lookups) instead of four when codes are at most 11 bits (always, from our encoder and the reference's): five 11-bit codes fit in the 57 bits of one load. On the level 1 corpus stream, Huffman decoding took about 45% less time; overall, decoding got about 6% faster at level 1 and 2% at level 3, since executing the sequences takes most of the time.
  - **Huffman coding for literal-heavy data** (after v0.6.0; zarr-fortran's float32 chunks, where most of a block is literals). Measured on 32 chunks of 1 MiB at level 3, alternating builds, MiB/s:
    - Data: noisy float32 (`sin` plus noise in the low mantissa bits, ratio 1.15, the zarr case), quantized float32 (ratio 2.6), English-like text (3.5), and random letters with skewed frequencies (1.9, few matches; it uses the two-symbol decoder).
    - **Decoding, the four streams in one loop body.** `huf_decode_4` and `huf_decode_4x2` called a per-stream `huf_decode_turn` four times per turn. It wasn't inlined, so the streams were decoded one after another. Now one loop body advances all four, each in its own local 64-bit container: noisy 870 → 905.
    - **Left-aligned containers.** Each container holds the unread bits at its top, so a lookup is a shift right by the constant `64 - hlog`, and consuming a code is a shift left by its length, as in the reference's fast loop. Before, each symbol needed a subtraction, a variable shift and a mask before its table load, all on the critical path. Noisy 905 → 1000, skewed 657 → 744. Quantized data and text don't change: executing sequences is over 90% of their decoding.
    - Not kept: one 16-bit table with symbol and length together (one load instead of two). The unpacking costs more than the load: noisy 905 → 840. Separate loops for 4 and 5 symbols per turn: within noise.
    - **The code-length sort.** `pre_split` cuts blocks into smaller ones, and each needs a Huffman code. Its insertion sort of up to 256 symbols was about 19% of compression time on noisy data. A radix sort on (frequency, symbol) keys gives the same order: about 12% of compression time saved.
    - **Depth limiting in one pass.** A code too deep for its limit was rebuilt with halved frequencies until it fit. Now codes are cut to the limit, and the Kraft sum is repaired one unit at a time (zlib's `gen_bitlen`): the deepest shorter leaf moves down a level, and the longest codes go to the rarest symbols. The code stays complete, as zstd needs. It made no measurable difference here (these blocks rarely needed a second build), but it bounds the work. The output sizes of the benchmark data didn't change. Deflate shares the routine.
    - **`huf_encode`** keeps its container in local variables, puts codes without masking them (table codes already fit their lengths), and flushes after five codes instead of four (5 × 11 bits plus up to 7 left over fit in 64): about 27% less time in it.
    - Overall, on noisy float32: decoding 895 → 1025 MiB/s (+15%), encoding 380 → 474 (+25%). Skewed letters decode 15% faster. Quantized data and text change within noise.
  - **Procedures from another module are not inlined** without link-time optimization. At level 19, `highbit`, `ml_code` and `count_match` (from `zip_zstd_tables` and `zip_zstd_match`) are real calls for every candidate and price. Private copies in `zip_zstd_opt` made level 19 16–24% faster on a 2 MB binary file and on source text, as fast as an `-flto` build, but only 4% faster on the 40 MB benchmark corpus, where walking the tree (mostly memory latency) takes almost all of the time. Most of the gain came from `highbit`, `ll_code` and `ml_code`, and only 2–4% from `count_match`. The copies were removed again: duplicated code is not worth a gain limited to levels 16–19 and some data. The README instead points to `-flto`, which gives the same gain. (With the new sequence loop, `-flto` changes decoding by only 1–3%.)
  - **Signed overflow:** XXH64 and the hashes need wrap-around multiplication, which standard Fortran doesn't have. XXH64 builds 64-bit products from 16- and 32-bit pieces. The match finders' hashes multiply a 32-bit value by an odd constant below 2^31, so the product fits in 63 bits.
  - **`merge` evaluates both arguments.** `merge(m_len(k - 1) + 1, min_match, k > 0)` read `m_len(-1)`, which `-fcheck=all` caught. Use an `if`.
  - **Table slots follow positions modulo the table size.** When the window slides, the hash-chain and binary-tree tables are rotated (`cshift`) by the shift, so each position keeps its slot. Without that, chains led to wrong (but still valid and checked) candidates after a slide, and the tree would lose its order.
  - **Old-decoder compatibility:** a compressed block must not be the first one of a frame if it is RLE, and an FSE table description followed by fewer than 4 bytes of bit stream is stored instead (decoders before 1.3.4 reject both). The reference does the same.
  - **Validation:** besides the test suite, the decoder was checked on 135 streams made by the `zstd` 1.5.7 command (levels 1–22, `--fast`, `--long`, small blocks, no content size, concatenated frames). The encoder's output was checked with that command at every level, including a 17 MB stream of unknown size at levels 1, 5, 12, 16 and 19, so that the window slides with every strategy.
- **Profiling on macOS:** `sample PID SECONDS -f out.txt` on the binary itself, started from `pixi run bash -c '...'` so the pixi wrapper isn't what gets sampled. The "Sort by top of stack" section is the useful part.
- **Scratch files live in `build/tmp`**, not `test/tmp`: fpm compiles every `.f90` under `test/`, so an extracted source file there broke the build.
- **FORD needs `dot -c` in the pixi env.** Conda's graphviz registers its layout plugins in a post-link script that pixi doesn't run, so the `docs` task runs `dot -c` first. FORD also reads `word:` at the start of a doc comment as a metadata key.

## Coding conventions

- **Documentation (FORD style):**
  - Every procedure, including private ones, test procedures and interface bodies, has a `!>` docstring directly above it.
  - Every dummy argument is declared on its own line, with an inline `!!` comment saying what it is.
- **Line length:** lines stay within the free-form limit of 132 characters, comments included.
- **Indentation:** 4 spaces, as set in the editor workspace.
