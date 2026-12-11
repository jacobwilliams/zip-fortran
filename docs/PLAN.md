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
- Compression methods other than 0 (stored) and 8 (deflate). Others are detected and reported as unsupported.
- Archives split across multiple disks or files
- Preserving Unix permissions or extended attributes
- Adding a whole directory recursively. Standard Fortran cannot list a directory's contents, so this is a candidate for v2 using C-library calls.

## Current state

- The pixi env (`pixi.toml`, `pixi.lock`) provides gfortran and fpm for linux-64, osx-64, osx-arm64 and win-64.
- **Phases 0 and 1 are done.** The project builds and tests with `pixi run test` and `pixi run test-release`. CI runs on Linux, macOS (arm64 and Intel) and Windows. The license is BSD-3-Clause.
- Archives with stored entries can be opened, listed, tested and extracted to a file, string or byte array. Deflated entries can be listed; extracting them comes in Phase 2.
- **Note:** fpm leaves out library modules that nothing `use`s. If the library ends up empty, macOS `ar` fails with "no archive members specified". The `zipf` app uses the library, so this no longer happens.

## Design decisions

### 1. Pure Fortran codecs
We write CRC-32, DEFLATE decompression (inflate) and DEFLATE compression ourselves. Methods 0 and 8 cover nearly every real ZIP file.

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
- C `rename` replaces an existing file on POSIX but fails on Windows. To replace an archive the same way on every platform:
  1. rename the original to a backup name
  2. rename the temp file to the original name
  3. delete the backup in Fortran

  If step 2 fails, the backup is renamed back. At no point is the original lost.
- **Path separator:** the library always builds local paths with `/`, which the Windows C runtime and gfortran accept. Paths given by the caller are used as they are. When checking entry names (zip slip), `\` and drive letters (`C:`) are treated as dangerous **on every platform**, so an archive behaves the same wherever it is extracted. Entry names inside the archive always use `/`, as the format requires.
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
We write the local header, stream the compressed data, then seek back and fill in the CRC and sizes. This avoids writing data descriptors (the trailing size record flagged by general-purpose bit 3). Reading still supports data descriptors, since other zip tools produce them.

### 7. Modifying archives
- Edits (removing or renaming entries, extracting with removal, adding to an existing archive) are queued, then applied when the archive is closed (or when `commit()` is called).
- Applying them writes a temp file in the same directory. Entries that are kept are copied as raw compressed bytes, without recompressing them.
- When writing succeeds, the temp file replaces the original using the backup-and-rename sequence in design decision 3. A failure at any point leaves the original archive untouched.
- Adding entries in `'a'` mode doesn't rewrite anything: the new data overwrites the old central directory at the end of the file, and a new central directory is written after it. The full rewrite is only needed when entries are removed or renamed.

## Module layout

| Module (`src/`) | Responsibility |
|---|---|
| `zip_kinds` | Integer kinds, format constants and record signatures |
| `zip_errors` | Error codes, `zip_error` type, message helpers |
| `zip_bytes` | Little-endian get/put, byte/string conversion, positioned file reads (`read_at`) |
| `zip_crc32` | Table-driven CRC-32 using slicing-by-8 |
| `zip_inflate` | Streaming DEFLATE decoder (RFC 1951) with fast lookup tables, bounds-checked |
| `zip_deflate` | LZ77 with hash chains, fixed and dynamic Huffman, levels 0–9 |
| `zip_format` | Local header, central directory, end-of-archive and ZIP64 records: parse and serialize |
| `zip_path` | Name normalization, UTF-8 flag (bit 11) and CP437 names, zip-slip checks |
| `zip_os` | The only C bindings (`rename`, `mkdir`); file delete, copy, exists and size in Fortran; safe archive replacement; temp file names |
| `zip_archives` | The `zip_archive` and `zip_entry` types: the main API |
| `zip_fortran` | Public module that re-exports the user-facing API |

**Command-line tool:** `app/zipf.f90`, with the commands `zipf l|t|x|a|d|r file.zip [args]`
(list, test, extract, add, delete, rename). It is useful in its own right and for
interoperability tests.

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

! inspect
do i = 1, z%count()
   call z%get_entry(i, e)  ! e%name, e%size, e%csize, e%crc, e%method, e%mtime, e%is_dir, e%comment
end do
if (z%has_entry('dir/a.txt')) ...       ! or: i = z%find('dir/a.txt'), 0 if absent

! extract: the entry stays in the archive by default
call z%extract('dir/a.txt', to_file='out/a.txt', stat=ist)
call z%extract('dir/a.txt', to_string=txt, stat=ist)
call z%extract('dir/a.txt', to_bytes=bytes, stat=ist)
call z%extract_all('outdir', stat=ist)

! extract and remove from the archive (needs mode='a')
call z%extract('dir/a.txt', to_file='out/a.txt', remove=.true., stat=ist)
call z%extract_all('outdir', remove=.true., stat=ist)   ! empties the archive

call z%test(stat=ist)   ! check every entry's CRC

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
call z%commit(stat=ist)   ! optional: apply queued edits now and keep the archive open
call z%close(stat=ist)
```

Options (in a `zip_options` type or as arguments):
- default compression level
- maximum extracted size and maximum compression ratio (zip-bomb guard)
- overwrite policy for extraction
- whether to allow unsafe paths (default: no)

## Robustness and security

- **Bounds:** every offset and length is checked against the file size before it is used. Records that point outside the file, overlap each other, or have unreasonable counts or name lengths are rejected.
- **Integrity:**
  - the CRC-32 is checked after every extraction
  - the output size must match the declared size
  - the local header must match the central directory entry it belongs to
- **Zip bombs:** extraction stops at the configured maximum output size or compression ratio.
- **Zip slip:** entry names with `..`, absolute paths or drive letters (`C:`), or names that would resolve outside the target directory, are refused when extracting to disk.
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
| `interop` | Fortran writes and Python verifies; Python writes and Fortran verifies |
| `bench` | Throughput against `zip`/`unzip` and Python `zipfile` |

### Test suites (`test/`)
- **CRC-32:** known values (`"123456789"` gives `CBF43926`) and empty input.
- **Inflate:** RFC 1951 cases (stored, fixed and dynamic blocks), plus invalid streams.
- **Deflate round-trip:** random data, highly repetitive data, incompressible data, 0 bytes, 1 byte, and sizes near the window size, at every level from 0 to 9.
- **Format:** parsing and serializing each record type, including ZIP64 extra fields.
- **Reading committed fixtures:**
  - stored and deflated entries
  - empty archive and empty file
  - directories, UTF-8 names, archive and entry comments
  - data descriptors, ZIP64, many entries
- **Malformed archives:** truncated, bad signatures, bad offsets, bad CRC, path traversal, zip bombs.
- **Modify:** remove, rename, extract with removal (single entries and all entries) and append. The rewritten archive must verify in both Fortran and Python. A simulated failure part-way through must leave the original intact. A failed extraction must leave its entry in the archive.
- **OS layer:** mkdir (nested and already existing), replacing an existing archive, delete, copy. These run on all 3 operating systems in CI.
- **Large files** (opt-in, not run in CI): entries over 4 GB and archives with more than 65,535 entries.

### Continuous integration
A GitHub Actions matrix (ubuntu-latest, macos-latest, windows-latest) using
`prefix-dev/setup-pixi` runs `pixi run test` and `pixi run interop` on every operating system.

## Phases

| # | Scope | Exit criteria |
|---|---|---|
| **0** ✅ | Setup: fix the build, compiler flags, pixi tasks, `.gitignore`, BSD-3-Clause `LICENSE`, test-drive, CI; first part of `zip_os` (the C bindings), so Windows CI proves they link | `pixi run test` passes on Linux, macOS and Windows CI |
| **1** ✅ | `zip_kinds`, `zip_errors`, `zip_bytes`, `zip_crc32`, `zip_format`, `zip_archives`; read-only access to **stored** entries; listing; malformed-archive and fuzz tests | Lists and extracts stored archives made by Python |
| **2** | `zip_inflate`; extract to file, string or bytes; `test()`; `zip_path`/`zip_os`; safety limits | Reads every fixture; malformed-archive suite and fuzzing never crash |
| **3** | Writer: stored entries first, then `zip_deflate` (fixed Huffman, then dynamic Huffman with lazy matching and levels) | Python `zipfile` reads all our output; compressed size within about 10% of zlib at the same level |
| **4** | ZIP64 read and write | Round-trip of an entry over 4 GB and of more than 65,535 entries |
| **5** | Modify: append mode, `remove`, `rename`, extract with `remove=.true.`, safe commit | Modify suite passes, including the simulated-failure test |
| **6** | Polish: `zipf` CLI, FORD API docs, README examples, benchmarks, tune hot loops | Documented and benchmarked; tag `v0.1.0` |

Phases 2 and 3 are the bulk of the work and the riskiest: they are the
hand-written compression code. Build them test-first against the RFC 1951 cases and Python output.

## Performance targets

- Inflate throughput within 2–3× of zlib.
- CRC-32 above 1 GB/s with slicing-by-8 at `-O3`.
- Memory use stays fixed while streaming, regardless of entry size (buffers plus a 32 KiB window, or the compressor's hash tables).
- Removing or renaming an entry costs one raw byte copy of the archive, with no recompression.

## Decisions log

| Topic | Decision |
|---|---|
| Moving files out of an archive | Means extraction: entries are either kept in the archive or removed from it (`remove=.true.`). No moving between archives. |
| C-library calls | Only where standard Fortran cannot do the job: `rename` and `mkdir`. Everything must work on Linux, macOS and Windows. |
| Preprocessor | None. OS macros aren't available from gfortran, and fpm drops OS-specific flags for dependencies (found in Phase 0). |
| Test framework | test-drive, as a dev-only dependency |
| License | BSD-3-Clause |
| Timestamps | Current time by default, or `mtime=` supplied by the caller. No C call to read a file's modification time. |

## References

- [PKWARE APPNOTE.TXT](https://pkware.cachefly.net/webdocs/casestudies/APPNOTE.TXT): the ZIP file format specification
- [RFC 1951](https://www.rfc-editor.org/rfc/rfc1951): DEFLATE compressed data format
- Mark Adler's `puff.c`: a small, readable reference inflate implementation
- Python `zipfile`: the interoperability reference

## Implementation notes

Lessons from implementation that aren't obvious from the code:

- **`newunit=` returns negative unit numbers.** Never use the unit's sign to mean "open". Track it with a separate logical.
- **A module can't share a name with a type it defines.** The modules are plural (`zip_errors`, `zip_archives`) and the types singular (`zip_error`, `zip_archive`).
- **`-128_int8` doesn't compile.** It is a minus sign applied to `128_int8`, which overflows. Write `-127_int8 - 1_int8`.
- **Validate before allocating.** Sizes in headers are untrusted. An entry is fully checked (`prepare_entry`) before memory is allocated from its declared size or an output file is created.
- **The CRC-32 tables are compile-time constants.** They are built with elemental intrinsics in `parameter` definitions, so there is no lazy initialization and the module is thread-safe. Measured speed is about 3 GiB/s at `-O3`, against a target of 1 GB/s.

## Coding conventions

- **Documentation (FORD style):**
  - Every procedure, including private ones, test procedures and interface bodies, has a `!>` docstring directly above it.
  - Every dummy argument is declared on its own line, with an inline `!!` comment saying what it is.
- **Line length:** lines stay within the free-form limit of 132 characters, comments included.
- **Indentation:** 4 spaces, as set in the editor workspace.
