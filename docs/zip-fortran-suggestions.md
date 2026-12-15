# Suggested changes to zip-fortran

These came up while making zarr-fortran read and write chunks in parallel with OpenMP and benchmarking it against zarr-python. All line numbers refer to zip-fortran tag `0.6.0` (commit `ad141d1`).

| # | Change | Kind | Effort |
|---|---|---|---|
| 1 | Check for a directory without writing a probe file into it | Bug: fails under read-only parents and between threads | Small |
| 2 | Report a zstd content-checksum mismatch as `ZIP_ERR_CRC` | Error code | Small |
| 3 | Code from and into the caller's arrays, without copies | Speed, API | Medium |
| 4 | Faster Huffman coding in zstd | Speed | Larger |
| 5 | Version strings still say 0.1.0 | Housekeeping | Trivial |
| 6 | Keep the coders thread safe | Note | None now |

zarr-fortran works around 1 to 3 itself, so none of these blocks it. Once zip-fortran has them, zarr-fortran can drop its workarounds.

---

## 1. `zip_dir_exists` writes a probe file

**Where:** `src/zip_os.f90:131-140` (`zip_dir_exists`), called from `zip_make_dir` (`:62-69`), which `zip_make_dirs` calls for each component of the path.

```fortran
open(newunit=iunit, file=path//'/.zip_fortran_probe', status='replace', ...)
exists = (ios == 0)
```

`mkdir` fails for a directory that already exists, so `zip_make_dir` then asks `zip_dir_exists`. That check creates and deletes a file in the directory, which goes wrong in three ways:

- **Absolute paths fail.** `zip_make_dirs('/Users/me/out/c/0', stat)` first tries `/Users`. `mkdir` fails because it exists, and the probe fails because `/Users` is not writable, so `stat /= 0`. On Linux the same happens with `/home`. In practice, `zip_make_dirs` works only for relative paths, or under a writable root.
- **Threads collide.** When two threads make directories under the same parent, both probe the same file. gfortran refuses to open a file that is already open on another unit, so one of them reports that an existing directory is missing.
- **Side effects.** Every ancestor directory is written to. Its modification time changes, file watchers and backup tools see activity, and an existing directory on a read-only file system is reported as missing.

**Suggested fix:** test with `opendir`/`closedir`. Both exist under these names on Linux, macOS and Windows (MinGW), so no preprocessor is needed. zarr-fortran's `zarr_os` already binds them this way.

```fortran
interface
    function c_opendir(path) bind(C, name='opendir') result(dir)
        import :: c_char, c_ptr
        character(kind=c_char), dimension(*), intent(in) :: path
        type(c_ptr) :: dir
    end function c_opendir
    function c_closedir(dir) bind(C, name='closedir') result(r)
        import :: c_ptr, c_int
        type(c_ptr), value :: dir
        integer(c_int) :: r
    end function c_closedir
end interface

!> True if `path` is an existing directory.
logical function zip_dir_exists(path) result(exists)
    character(len=*), intent(in) :: path  !! directory to look for
    type(c_ptr) :: dir
    integer(c_int) :: r
    dir = c_opendir(path // c_null_char)
    exists = c_associated(dir)
    if (exists) r = c_closedir(dir)
end function zip_dir_exists
```

`zip_make_dirs` could also check first and only call `mkdir` for missing components, so existing ancestors are never touched. zarr-fortran's `zarr_make_dirs` does this.

**Caveats:**
- `opendir` needs read permission on the directory, so a directory with execute-only permission (rare) would look missing.
- The current doc comment says "a directory we can create files in". If any caller needs to know that a directory is writable, that should be a separate check. `zip_make_dir` is the only caller in 0.6.0.

**What zarr-fortran does meanwhile:** it has its own `zarr_make_dirs` (`opendir` check, then `zip_make_dir` for the missing parts), run inside an OpenMP critical section.

---

## 2. A zstd checksum mismatch is reported as `ZIP_ERR_FORMAT`

**Where:** `src/zip_zstd_decode.f90:413-421`. Every failure in the decoder goes through `fail` (`:126-130`), which always sets `ZIP_ERR_FORMAT`:

```fortran
if (le(in_pos, 4) /= iand(xxh%digest(), int(z'FFFFFFFF', int64))) then
    call fail('content checksum mismatch')
```

When the frame is well formed but its XXH64 content checksum does not match, the data is damaged, not malformed. `ZIP_ERR_CRC` ("data does not match its CRC-32") is the code callers already test for damaged data, as with ZIP entries.

**Suggested fix:** give `fail` an optional code, and pass `ZIP_ERR_CRC` here. Optionally, widen the doc comment of `ZIP_ERR_CRC` to "does not match its checksum". "Truncated content checksum" should stay `ZIP_ERR_FORMAT`.

**Effect on zarr-fortran:** it maps `ZIP_ERR_CRC` to `ZARR_ERR_CHECKSUM` and everything else to `ZARR_ERR_CORRUPT`. Its test accepts either code for now.

---

## 3. Coding from and into the caller's arrays

`zstd_compress`, `zstd_decompress`, `deflate` and `inflate` take a `byte_source` and a `byte_sink`. For data that is already in memory, which is every Zarr chunk, the built-in types add copies:

- `memory_source` (`src/zip_stream.f90:56-62`) holds its own `allocatable` copy of the data, so the caller copies the input into it.
- `memory_sink%bytes()` (`:148-157`) returns a copy of what was written.
- In the decoders, the input is copied from the source into the decoder's input buffer, and the output is copied from the decoder's window into the sink.

zarr-fortran now has its own glue (`src/codecs/zarr_zip_io.f90`):
- a source that reads the caller's array through a pointer;
- a sink allocated to the expected size up front;
- `move_alloc` of the sink's storage when it ends exactly full.

Even so, in the profile below, reading from our source and the `memmove`s still take about 12% of a zstd read.

**Suggested API**, for whole buffers in memory:

```fortran
subroutine zstd_compress_bytes(input, output, level, err, checksum)
    integer(int8), intent(in), contiguous :: input(:)       !! the data
    integer(int8), allocatable, intent(out) :: output(:)    !! the frame
    integer, intent(in) :: level
    type(zip_error), intent(inout) :: err
    logical, intent(in), optional :: checksum

subroutine zstd_decompress_bytes(input, output, err, expected)
    integer(int8), intent(in), contiguous :: input(:)       !! one or more frames
    integer(int8), allocatable, intent(out) :: output(:)    !! the data
    type(zip_error), intent(inout) :: err
    integer(int64), intent(in), optional :: expected        !! size of the output, if known
```

The same pair would help for raw DEFLATE.

**How these would save copies:**
- The decoder can read `input` in place.
- When the frame header gives the content size (or `expected` does) and the frame is a single segment, it can decode straight into `output` instead of a window that is then flushed.
- The encoder can match against `input` in place, and size `output` from the frame bound.

**Smaller steps,** if a new API is too much:
- A source that borrows the caller's array instead of copying it.
- `memory_sink%take(output)`, which moves the storage out with `move_alloc` when it is exactly full.

These are what `zarr_zip_io` does now.

---

## 4. Faster Huffman coding in zstd

zstd is the one codec where zarr-fortran is still slower than zarr-python, which uses the C libzstd through numcodecs. On one thread, zarr-fortran reaches 0.55× of zarr-python's speed for writes and 0.85× for reads. Huffman coding of the literals is the largest share:

**Writing a zstd array, one thread** (4,770 samples):

| Function | Samples | Share |
|---|--:|--:|
| `zip_zstd_encode::huf_encode` | 1,223 | 26% |
| `zip_zstd_encode::zstd_compress` (its own code, with what is inlined into it) | 901 | 19% |
| `zip_zstd_match::block_dfast` | 721 | 15% |
| `zip_huffman::huffman_lengths` | 680 | 14% |
| `memmove` | 326 | 7% |
| zip-fortran in all | about 3,610 | 76% |

**Reading a zstd array, one thread** (4,744 samples):

| Function | Samples | Share |
|---|--:|--:|
| `huf_decode_turn` | 2,187 | 46% |
| `huf_decode_4` | 375 | 8% |
| `huf_decode_turn_x2` + `huf_decode_4x2` | 331 | 7% |
| Huffman decoding in all | 2,893 | 61% |
| `zstd_decompress` (its own code) | 386 | 8% |
| file `read` | 395 | 8% |
| zarr-fortran's source (`array_source_read`) + `memmove` | 584 | 12% |

The suggestions below come from reading the code next to these profiles. They should be measured one at a time.

### Decoding (`src/zip_zstd_decode.f90:1167-1225`)

- **Interleave the four streams.**
  - `huf_decode_turn` is not inlined: it appears as its own function in the profile.
  - `huf_decode_4` calls it once for each stream, one stream after another.
  - The reference decoder (`HUF_decompress4X1_usingDTable_internal_body`) advances the four bit streams in one loop body, so the CPU overlaps their table lookups.
  - Keeping the four bit containers in local variables in a single loop should help most.
- **One table entry per lookup.**
  - Each symbol now loads `hsym(idx)` (`int8`) and `hnb(idx)` (default `integer`) from two tables.
  - Packing both into one 16-bit entry, as the reference's `HUF_DEltX1` does, halves the loads.
  - It also shrinks the table from 10 KiB to 4 KiB at `hlog = 11`.

### Encoding (`src/zip_zstd_encode.f90:941-969`, `src/zip_huffman.f90:93-105`)

- **`huffman_lengths` (14%).**
  - How it works now: when the code is deeper than the limit (11 bits for zstd literals), it halves the frequencies and builds the whole code again. Each build insertion-sorts up to 256 symbols, which is O(n²).
  - It runs for every block, so for literal distributions with a long tail it likely builds several times per block.
  - Suggested fix: sort once, then limit the depth in one pass over the lengths, like the reference's `HUF_setMaxHeight`.
  - At least, a counting sort or heap instead of the insertion sort.
  - Deflate shares this routine and would gain too.
- **`huf_encode` (26%), smaller gains:**
  - Store each code and its length in one 32-bit table entry, so each symbol needs one load instead of two.
  - Skip the mask in `put_bits`, since table codes already fit in their length.
  - In `flush_bits`, store the 8 bytes directly instead of going through `transfer` into a temporary.

**How these were measured:**
- macOS `sample` on zarr-fortran's benchmark program (`bench/bench.f90`, built by fpm 0.14's release profile with gfortran 16.2) on an Apple M5, with `OMP_NUM_THREADS=1`.
- The data: a 64 MiB float32 array in 1 MiB chunks, compressed with zstd at its default level.
- To repeat: `pixi run -e py bench` in zarr-fortran; doc/performance.md describes the method.

---

## 5. Version strings

At tag `0.6.0`, both `fpm.toml` (`version = "0.1.0"`) and `zip_fortran_version` in `src/zip_fortran.f90:15` still say `0.1.0`. fpm records the dependency as version 0.1.0 in `build/cache.toml`.

---

## 6. Thread safety: keep the coders as they are

zarr-fortran calls zstd, deflate and inflate from several OpenMP threads at once. It checked 0.6.0's coders for shared state (gfortran's `-fdump-tree-original` output) and found none: there are no `save` variables and no module variables that change. Please keep it that way.

One gfortran trap to know about: gfortran 14 to 16.2 keeps the length of a `character(len=:), allocatable` function result in a static variable of the caller, so calls from two threads at once race. The coders do not call such functions. These do, and are not safe to call from threads at once:
- `zip_error_name`;
- the private `itoa` functions;
- `join_path`, `parent_dir`, `cp437_to_utf8`, `default_name`, `bytes_to_string` and `za_get_comment`.

If any of them come to be used on the coding paths, give them explicit-length results (for example `character(len=digits(i))`) or make them subroutines.
