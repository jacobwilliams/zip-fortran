# zip-fortran

Read, write and modify ZIP archives in pure modern Fortran.

- Lists, tests and extracts entries to a file, a directory, a string or a byte array.
- Writes new archives from files, strings, byte arrays and directory entries, at compression levels 0–9.
- Modifies existing archives: add, remove or rename entries, or extract and remove them. Changes are committed safely, so the original file is replaced only when the new one is complete.
- Supports ZIP64: entries and archives over 4 GiB, and more than 65,535 entries. It is used automatically when needed.
- Includes its own deflate and inflate written in Fortran. Output is slightly smaller than zlib's at every level.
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
pixi run -e py interop  # check our archives with Python's zipfile; compare sizes with zlib
pixi run -e py bench    # benchmark against zlib and Info-ZIP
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
call z%add_dir('empty/')
call z%set_comment('created by my_program')
call z%close(stat=ist)                                 ! the file appears only now
```

Level 0 stores the data uncompressed. Levels 1–9 deflate it, and the default is 6. If compression would make an entry larger, it is stored instead.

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
       zipf c ARCHIVE [-0..-9] FILE...    create ARCHIVE from files
       zipf a ARCHIVE [-0..-9] FILE...    add files to ARCHIVE
       zipf d ARCHIVE NAME...             delete entries
       zipf r ARCHIVE OLD NEW             rename an entry
       zipf --version
```

Install it with `fpm install --profile release`, or run it with `pixi run run -- l some.zip`. It exits with status 1 on errors and status 2 on usage errors.

## Performance

These numbers come from `pixi run -e py bench`: a 40 MB mixed corpus (text, CSV, source code, random bytes) on an Apple M-series Mac with gfortran 16 `-O3`, best of 3. MB/s are of uncompressed data. zlib is version 1.3.2, used through Python's [`zipfile`](https://docs.python.org/3/library/zipfile.html) and [`zlib`](https://docs.python.org/3/library/zlib.html) modules (from the pixi `py` environment). Info-ZIP is the `zip` 3.0 and `unzip` 6.00 that ship with macOS.

| operation                 | zip-fortran | [zlib](https://zlib.net) (Python) | [Info-ZIP](https://infozip.sourceforge.net) |
|---------------------------|------------:|--------------:|---------:|
| write, level 1            |    153 MB/s |      157 MB/s | 118 MB/s |
| write, level 6            |     55 MB/s |       35 MB/s |  33 MB/s |
| write, level 9            |     30 MB/s |       19 MB/s |  19 MB/s |
| read, level 1 archive     |    718 MB/s |      601 MB/s | 208 MB/s |
| read, level 6 archive     |    743 MB/s |      667 MB/s | 234 MB/s |
| read, level 9 archive     |    738 MB/s |      662 MB/s | 233 MB/s |

"Read" is decompressing and checking the CRC (`test`), without writing the output anywhere.

Decompression is about 10–15% faster than Python's zlib at every level. Compression is about as fast as zlib at level 1 and about 1.6× faster at levels 6 and 9, and its output is 0.5–1.6% smaller (level 1: 19.94 MB vs zlib's 20.26 MB; level 6: 18.27 vs 18.41 MB; level 9: 18.23 vs 18.32 MB). zlib's CRC-32 uses hardware instructions, while ours is a portable slicing-by-16 table lookup.

## Limitations

- Supports only the stored and deflate methods. Archives that use others (bzip2, LZMA, zstd, …) can be listed and modified, but those entries cannot be extracted.
- No encryption: encrypted entries are reported, not extracted.
- No multi-disk (split) archives.
- `add_file` adds one file. There is no recursive directory walk, because standard Fortran cannot list directories.
- Entry timestamps default to the current time (standard Fortran cannot read a file's modification time). Pass `mtime=` to record a specific time.
- File permissions are not stored or restored.

## License

BSD-3-Clause. See [LICENSE](LICENSE).
