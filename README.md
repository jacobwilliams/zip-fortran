# zip-fortran

Read and write ZIP archives in pure modern Fortran.

> **Status:** early development. See [docs/PLAN.md](docs/PLAN.md) for the design and roadmap.

## Building

The toolchain (gfortran and fpm) is provided by [pixi](https://pixi.sh):

```sh
pixi run build          # debug build with runtime checks
pixi run test           # test suite, debug
pixi run test-release   # test suite, optimized
pixi run run            # the zipf command-line tool
pixi run -e py interop  # check our archives with Python's zipfile; compare sizes with zlib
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

## License

BSD-3-Clause. See [LICENSE](LICENSE).
