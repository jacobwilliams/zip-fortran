---
project: zip-fortran
summary: Read and write ZIP archives (deflate and Zstandard) in pure modern Fortran.
author: Jacob Williams
license: bsd
src_dir: ./src
output_dir: ./build/doc
project_github: https://github.com/jacobwilliams/zip-fortran
predocmark: >
docmark: !
display: public
         protected
source: true
graph: false
search: true
md_extensions: markdown.extensions.toc
---

zip-fortran reads, writes and modifies ZIP archives (including ZIP64) with
deflate or Zstandard compression, written entirely in standard Fortran.

Start with the `zip_fortran` module, which re-exports the public API: the
`zip_archive` type and its type-bound procedures, `zip_entry`, the error
codes, and `crc32`.

See the [README](https://github.com/jacobwilliams/zip-fortran#readme) for examples.
