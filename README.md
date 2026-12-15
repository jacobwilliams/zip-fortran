# zip-fortran

[![Language](https://img.shields.io/badge/-Fortran-734f96?logo=fortran&logoColor=white)](https://github.com/topics/fortran)
[![Docs](https://img.shields.io/badge/docs-API%20reference-blue.svg)](https://jacobwilliams.github.io/zip-fortran/)
[![CI](https://github.com/jacobwilliams/zip-fortran/actions/workflows/ci.yml/badge.svg)](https://github.com/jacobwilliams/zip-fortran/actions/workflows/ci.yml)
[![codecov](https://codecov.io/gh/jacobwilliams/zip-fortran/branch/master/graph/badge.svg)](https://codecov.io/gh/jacobwilliams/zip-fortran)

Read, write and modify ZIP archives in pure modern Fortran.

- Lists, tests and extracts entries to a file, a directory, a string or a byte array.
- Writes new archives from files, strings, byte arrays and directory entries, compressed with deflate (levels 1–9) or Zstandard (levels 1–19), or stored.
- Modifies existing archives: add, remove or rename entries, or extract and remove them. Changes are committed safely, so the original file is replaced only when the new one is complete.
- Supports ZIP64: entries and archives over 4 GiB, and more than 65,535 entries. It is used automatically when needed.
- Includes its own deflate and inflate written in Fortran. Output is slightly smaller than zlib's at every level.
- Includes its own Zstandard (zstd) compressor and decompressor, also in Fortran, ported from the [reference implementation](https://github.com/facebook/zstd). Entries use ZIP method 93, which Python 3.14's `zipfile` and other zstd-aware tools read and write. Output is within about 1% of libzstd's at every level.
- Is robust against bad input: it checks CRCs, rejects unsafe paths (`..`, absolute paths) on extraction, has optional size limits against zip bombs, and is fuzz-tested.
- Is standard Fortran 2018 with no dependencies. The only C it touches is the C library's `rename` and `mkdir`, through `bind(C)`, because standard Fortran has no way to rename files or create directories. It is tested on Linux, macOS and Windows.
- Ships with `zipf`, a small command-line tool.

## Building

The toolchain (gfortran and fpm) is provided by [pixi](https://pixi.sh):

```sh
pixi run build          # debug build with runtime checks
pixi run test           # test suite, debug
pixi run test-release   # test suite, optimized
pixi run run -- --help  # the zipf command-line tool
pixi run -e docs docs   # API documentation (FORD) into build/doc
pixi run -e py interop  # check our archives with Python's zipfile; compare sizes with zlib and libzstd
pixi run -e py bench    # benchmark against zlib, libzstd and Info-ZIP
pixi run test-large     # also test ZIP64 with entries over 4 GiB (needs ~4.5 GB of disk)
```

Without pixi, any recent gfortran and [fpm](https://fpm.fortran-lang.org) work:

```sh
fpm test
```

## Using it from fpm

```toml
[dependencies]
zip-fortran.git = "https://github.com/jacobwilliams/zip-fortran"
```

Everything is in one module: `use zip_fortran`.

## Examples

### Reading

```fortran
use zip_fortran
type(zip_archive) :: z
type(zip_entry) :: e
character(len=:), allocatable :: text, msg
integer :: i, ist

call z%open('data.zip', stat=ist, errmsg=msg)
if (ist /= ZIP_OK) error stop msg

do i = 1, z%count()
    call z%get_entry(i, e)
    print '(i12,2x,a)', e%size, e%name
end do

call z%extract('notes/readme.txt', to_string=text)   ! into a string
call z%extract('img/logo.png', to_file='logo.png')   ! into a file
call z%extract('img/logo.png', to_dir='out')         ! to out/img/logo.png
call z%extract_all('out')                            ! everything
call z%test(stat=ist)                                ! check every CRC
call z%close()
```

An entry can also be extracted by its index (`call z%extract(3, to_bytes=buf)`).
Use `z%has_entry(name)` or `z%find(name)` to look one up.

### Writing

```fortran
call z%open('new.zip', 'w')
call z%add_file('results.csv')                         ! stored under its own path
call z%add_file('/tmp/run42/log.txt', as='logs/run42.txt', level=9)
call z%add_string('summary.txt', 'converged after 12 iterations'//new_line('a'))
call z%add_bytes('state.bin', bytes)                   ! integer(int8) array
call z%add_file('big.dat', method=zip_method_zstd)     ! Zstandard, level 3
call z%add_file('archive.dat', level=19, method=zip_method_zstd)
call z%add_dir('empty/')
call z%set_comment('created by my_program')
call z%close(stat=ist)                                 ! the file appears only now
```

The method is deflate unless `method=zip_method_zstd` is given. Deflate levels are 1–9 (default 6); Zstandard levels are 1–19 (default 3, as in the `zstd` tool). Level 0 stores the data uncompressed, whatever the method. If compression would make an entry larger, it is stored instead.

Choosing between them (see [Performance](#performance)): Zstandard level 3 writes about four times as fast as deflate level 6, with output about the same size. Zstandard level 19 writes slowly but is 9–15% smaller than deflate level 9. zip-fortran reads Zstandard entries 30–50% faster than deflated ones. Use deflate when the archive must open in older tools: Info-ZIP's `unzip` 6.00, for example, cannot extract Zstandard entries.

### Modifying

```fortran
call z%open('data.zip', 'a')                  ! creates the file if there is none
call z%add_string('new.txt', 'hello')
call z%rename('old/name.txt', 'new/name.txt')
call z%remove('obsolete.dat')
call z%extract('inbox/job1.txt', to_dir='work', remove=.true.)   ! move it out
call z%close()                                ! or z%commit() to save and keep going
```

Unchanged entries are copied as they are, without being recompressed. `call z%close(discard=.true.)` drops all the changes.

### Compressing arrays in memory

The codecs can also be used on their own, without an archive. Each one takes an array and returns a new array:

```fortran
use zip_fortran
integer(int8), allocatable :: data(:), frame(:), back(:)
type(zip_error) :: err

call zstd_compress_bytes(data, frame, 3, err)    ! one Zstandard frame, level 1..19
call zstd_decompress_bytes(frame, back, err)     ! any number of frames
call deflate_bytes(data, frame, 6, err)          ! raw DEFLATE, level 0..9
call inflate_bytes(frame, back, err, expected=size(data, kind=int64))
if (.not. err%ok()) print *, err%message
```

The input is read where it is, without a copy. The output is allocated once, at its final size, when that is known. That size comes from the optional `expected` argument or, for Zstandard, from the size recorded in the frame. `expected` only decides how the output is allocated. Check `size(back)` to confirm the size. On failure the output is empty.

### Errors

Every operation that can fail takes optional `stat` and `errmsg` arguments. `stat` is `ZIP_OK` on success, or one of the `ZIP_ERR_*` codes: `ZIP_ERR_IO`, `ZIP_ERR_NOT_ZIP`, `ZIP_ERR_FORMAT`, `ZIP_ERR_UNSUPPORTED`, `ZIP_ERR_CRC`, `ZIP_ERR_NOT_FOUND`, `ZIP_ERR_ARGUMENT`, `ZIP_ERR_LIMIT` or `ZIP_ERR_UNSAFE_PATH`. `z%last_error()` returns the most recent error.

Archives from untrusted sources can be given limits before extraction:

```fortran
call z%set_limits(max_entry_size=100_int64*1024**2, max_total_size=1_int64*1024**3)
```

## Command-line tool

```text
usage: zipf l ARCHIVE                     list entries
       zipf t ARCHIVE                     test every entry
       zipf x ARCHIVE [-d DIR] [NAME...]  extract (all, or the named entries)
       zipf p ARCHIVE NAME                print an entry to standard output
       zipf c ARCHIVE [OPTIONS] FILE...   create ARCHIVE from files
       zipf a ARCHIVE [OPTIONS] FILE...   add files to ARCHIVE
       zipf d ARCHIVE NAME...             delete entries
       zipf r ARCHIVE OLD NEW             rename an entry
       zipf --version
options of c and a: -0 .. -9  deflate level (default 6, -0 stores)
                    --zstd    use Zstandard, levels -1 .. -19 (default 3)
```

Install it with `fpm install --profile release`, or run it with `pixi run run -- l some.zip`. It exits with status 1 on errors and status 2 on usage errors.

## Performance

These numbers come from `pixi run -e py bench`: a 40 MB mixed corpus (text, CSV, source code, random bytes) on an Apple M-series Mac with gfortran 16 `-O3`, best of 3 (one run for writing at Zstandard levels 16–19). MB/s are of uncompressed data. zlib 1.3.2 and libzstd 1.6.0 are used through Python's [`zipfile`](https://docs.python.org/3/library/zipfile.html), [`zlib`](https://docs.python.org/3/library/zlib.html) and [`compression.zstd`](https://docs.python.org/3/library/compression.zstd.html) modules (Python 3.15, from the pixi `py` environment). Info-ZIP is the `zip` 3.0 and `unzip` 6.00 that ship with macOS.

Deflate:

| operation                 | zip-fortran | [zlib](https://zlib.net) (Python) | [Info-ZIP](https://infozip.sourceforge.net) |
|---------------------------|------------:|--------------:|---------:|
| write, level 1            |    154 MB/s |      155 MB/s | 101 MB/s |
| write, level 6            |     56 MB/s |       35 MB/s |  33 MB/s |
| write, level 9            |     31 MB/s |       20 MB/s |  18 MB/s |
| read, level 1 archive     |    716 MB/s |      630 MB/s | 201 MB/s |
| read, level 6 archive     |    744 MB/s |      689 MB/s | 231 MB/s |
| read, level 9 archive     |    745 MB/s |      689 MB/s | 231 MB/s |

Zstandard:

| level | write, zip-fortran | write, [libzstd](https://github.com/facebook/zstd) | read, zip-fortran | read, libzstd | size, zip-fortran | size, libzstd |
|------:|------------:|------------:|------------:|------------:|---------:|---------:|
| 1     | 447 MB/s    | 634 MB/s    | 1134 MB/s   | 1801 MB/s   | 17.12 MB | 18.03 MB |
| 2     | 378 MB/s    | 586 MB/s    | 1081 MB/s   | 1729 MB/s   | 17.14 MB | 17.14 MB |
| 3     | 287 MB/s    | 425 MB/s    | 985 MB/s    | 1737 MB/s   | 17.19 MB | 17.23 MB |
| 4     | 236 MB/s    | 411 MB/s    | 938 MB/s    | 1580 MB/s   | 17.19 MB | 17.23 MB |
| 5     | 141 MB/s    | 255 MB/s    | 982 MB/s    | 1463 MB/s   | 17.05 MB | 17.04 MB |
| 6     | 98 MB/s     | 168 MB/s    | 1019 MB/s   | 1595 MB/s   | 16.80 MB | 16.80 MB |
| 7     | 84 MB/s     | 139 MB/s    | 1041 MB/s   | 1656 MB/s   | 16.70 MB | 16.70 MB |
| 8     | 64 MB/s     | 104 MB/s    | 965 MB/s    | 1735 MB/s   | 16.69 MB | 16.69 MB |
| 9     | 50 MB/s     | 101 MB/s    | 970 MB/s    | 1686 MB/s   | 16.69 MB | 16.68 MB |
| 10    | 43 MB/s     | 71 MB/s     | 977 MB/s    | 1713 MB/s   | 16.56 MB | 16.56 MB |
| 11    | 31 MB/s     | 45 MB/s     | 991 MB/s    | 1718 MB/s   | 16.46 MB | 16.46 MB |
| 12    | 28 MB/s     | 42 MB/s     | 992 MB/s    | 1769 MB/s   | 16.45 MB | 16.45 MB |
| 13    | 29 MB/s     | 15 MB/s     | 938 MB/s    | 1766 MB/s   | 16.64 MB | 16.38 MB |
| 14    | 15 MB/s     | 11 MB/s     | 975 MB/s    | 1716 MB/s   | 16.53 MB | 16.24 MB |
| 15    | 8.5 MB/s    | 7.4 MB/s    | 972 MB/s    | 1717 MB/s   | 16.43 MB | 16.17 MB |
| 16    | 5.1 MB/s    | 8.2 MB/s    | 1100 MB/s   | 1838 MB/s   | 15.59 MB | 15.59 MB |
| 17    | 3.9 MB/s    | 4.7 MB/s    | 898 MB/s    | 1927 MB/s   | 15.58 MB | 15.58 MB |
| 18    | 3.3 MB/s    | 4.0 MB/s    | 1071 MB/s   | 1877 MB/s   | 15.53 MB | 15.53 MB |
| 19    | 2.5 MB/s    | 2.8 MB/s    | 1066 MB/s   | 1794 MB/s   | 15.51 MB | 15.51 MB |

"Read" is decompressing and checking the CRC (`test`), without writing the output anywhere.

Deflate decompression is about 8–14% faster than Python's zlib at every level. Compression is as fast as zlib at level 1 and about 1.6× faster at levels 6 and 9, and its output is 0.5–1.6% smaller (level 1: 19.91 MB vs zlib's 20.23 MB; level 6: 18.26 vs 18.40 MB; level 9: 18.23 vs 18.32 MB). zlib's CRC-32 uses hardware instructions, while ours is a portable slicing-by-16 table lookup.

Zstandard compression runs at 50–71% of libzstd's speed at levels 1–12 and 62–89% at levels 16–19. Levels 13–15 are faster than libzstd but 1.5–1.8% larger, because their `btlazy2` strategy searches hash chains instead of the reference's binary tree. At every other level the output is within 0.2% of libzstd's size, and at level 1 it is 5% smaller. Decompression runs at about 60% of libzstd's speed (47–67% across levels), 30–55% faster than our inflate. Levels 5–12 use the reference's row match finder, which compares 16 to 64 one-byte tags per search: libzstd does this with SIMD instructions, zip-fortran four at a time in ordinary integer arithmetic. libzstd also prefetches memory, which standard Fortran cannot do.

Building with link-time optimization lets the compiler inline small helper functions across modules. With gfortran (`fpm build --profile release --flag "-flto"`), this makes Zstandard levels 16–19 compress about 15–25% faster on some data (only a few percent on the benchmark corpus, where the search is limited by memory). It makes little difference elsewhere. The numbers above are without it.

## Limitations

- Supports the stored, deflate and Zstandard methods. Archives that use others (bzip2, LZMA, …) can be listed and modified, but those entries cannot be extracted.
- Zstandard: levels 1–19 (not the reference's negative "fast" levels or levels 20–22), no dictionaries (ZIP files don't use them), and windows up to 128 MiB when reading (the reference's default limit). The reference also splits blocks a second way, by their sequences, at levels 16–19; without that, some binary data comes out about 1% larger at those levels.
- No encryption: encrypted entries are reported, not extracted.
- No multi-disk (split) archives.
- `add_file` adds one file. There is no recursive directory walk, because standard Fortran cannot list directories.
- Entry timestamps default to the current time (standard Fortran cannot read a file's modification time). Pass `mtime=` to record a specific time.
- File permissions are not stored or restored.

## License

BSD-3-Clause. See [LICENSE](LICENSE).

The Zstandard code (`src/zip_zstd_*.f90`, `src/zip_fse.f90`, `src/zip_xxhash64.f90`) is ported from the [Zstandard reference implementation](https://github.com/facebook/zstd), Copyright (c) Meta Platforms, Inc. and affiliates, under its BSD license: see [LICENSE-zstd](LICENSE-zstd).
