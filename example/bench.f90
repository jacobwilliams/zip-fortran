!> Benchmark of the public API, run by test/bench/bench.py (`pixi run -e py bench`).
!>
!> Usage: bench OUTDIR FILE
!>
!> Prints one line per measurement, `name seconds bytes_in bytes_out`:
!>  * crc32: crc32_update over FILE held in memory
!>  * write_N: add_file(FILE, level=N) into OUTDIR/bench_N.zip, including close
!>  * read_N: test() of that archive (inflate and CRC check, nothing written)
!>  * extract_N: extract to OUTDIR/bench_N.out
!>  * decompress_N: inflate_bytes on the entry's raw compressed data, held
!>    in memory (no CRC; test/bench/bench.py decodes the same bytes with
!>    zlib and libzstd)
!>  * zwrite_N, zread_N, zextract_N, zdecompress_N: the same with
!>    method=zip_method_zstd (zstd_decompress_bytes)
!> Each is the fastest of several runs (one write at Zstandard levels 16-19).
program bench
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64, output_unit
    use zip_fortran
    implicit none

    integer, parameter :: repeats = 3
    integer, parameter :: levels(*) = [1, 6, 9]          ! deflate
    integer :: i
    integer, parameter :: zstd_levels(*) = [(i, i = 1, 19)]  ! Zstandard
    character(len=:), allocatable :: outdir, file, zipname
    integer(int8), allocatable :: data(:), raw(:), out(:)
    type(zip_error) :: cerr
    integer(int64) :: n, crc
    type(zip_archive) :: z
    type(zip_entry) :: e
    real(real64) :: t, best
    integer :: u, k, r, lev, method
    character(len=8) :: tag
    character(len=:), allocatable :: prefix

    if (command_argument_count() /= 2) error stop 'usage: bench OUTDIR FILE'
    outdir = argument(1)
    file = argument(2)

    open(newunit=u, file=file, status='old', access='stream', form='unformatted', action='read')
    inquire(unit=u, size=n)
    allocate(data(n))
    read(u) data
    close(u)

    best = huge(1.0_real64)
    crc = 0
    do r = 1, repeats
        t = now()
        crc = crc32_update(crc, data)     ! chained, so the call cannot be optimized away
        best = min(best, now() - t)
    end do
    if (crc < 0) print *, crc
    call report('crc32', best, n, n)

    do k = 1, size(levels) + size(zstd_levels)
        if (k <= size(levels)) then
            lev = levels(k)
            method = zip_method_deflated
            prefix = ''
        else
            lev = zstd_levels(k - size(levels))
            method = zip_method_zstd
            prefix = 'z'
        end if
        write(tag, '(i0)') lev
        zipname = outdir//'/bench_'//prefix//trim(tag)//'.zip'
        best = huge(1.0_real64)
        do r = 1, merge(1, repeats, lev >= 16)    ! Zstandard levels 16-19 are slow: once is enough
            t = now()
            call z%open(zipname, mode='w')
            call z%add_file(file, as='data', level=lev, method=method)
            call z%close()
            best = min(best, now() - t)
        end do
        call z%open(zipname)
        call z%get_entry(1, e)
        call report(prefix//'write_'//trim(tag), best, n, e%compressed_size)
        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            call z%test()
            best = min(best, now() - t)
        end do
        call report(prefix//'read_'//trim(tag), best, e%compressed_size, n)
        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            call z%extract(1, to_file=outdir//'/bench_'//prefix//trim(tag)//'.out')
            best = min(best, now() - t)
        end do
        call report(prefix//'extract_'//trim(tag), best, e%compressed_size, n)
        call z%close()
        raw = raw_entry(zipname, e%compressed_size)
        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            if (method == zip_method_zstd) then
                call zstd_decompress_bytes(raw, out, cerr, expected=n)
            else
                call inflate_bytes(raw, out, cerr, expected=n)
            end if
            best = min(best, now() - t)
            if (.not. cerr%ok() .or. size(out, kind=int64) /= n) error stop 'decompression failed'
            deallocate(out)
        end do
        call report(prefix//'decompress_'//trim(tag), best, e%compressed_size, n)
    end do

contains

    !> Wall-clock time in seconds.
    function now() result(s)
        real(real64) :: s
        integer(int64) :: count, rate
        call system_clock(count, rate)
        s = real(count, real64) / real(rate, real64)
    end function now

    !> Print one measurement.
    subroutine report(name, seconds, bytes_in, bytes_out)
        character(len=*), intent(in) :: name  !! what was measured
        real(real64), intent(in) :: seconds  !! fastest time
        integer(int64), intent(in) :: bytes_in  !! bytes consumed
        integer(int64), intent(in) :: bytes_out  !! bytes produced
        write(output_unit, '(a,1x,es12.5,1x,i0,1x,i0)') name, seconds, bytes_in, bytes_out
    end subroutine report

    !> The compressed data of the first entry of a one-entry archive: it
    !> follows the local header (30 bytes, the name and the extra field).
    function raw_entry(name, csize) result(b)
        character(len=*), intent(in) :: name  !! the archive
        integer(int64), intent(in) :: csize  !! the entry's compressed size
        integer(int8), allocatable :: b(:)
        integer(int8) :: hdr(30)
        integer :: u, skip
        open(newunit=u, file=name, status='old', access='stream', form='unformatted', action='read')
        read(u, pos=1) hdr
        skip = le16(hdr(27:28)) + le16(hdr(29:30))
        allocate(b(csize))
        read(u, pos=31 + skip) b
        close(u)
    end function raw_entry

    !> Little-endian 16-bit value of two bytes.
    pure integer function le16(b)
        integer(int8), intent(in) :: b(2)  !! the bytes
        le16 = iand(int(b(1)), 255) + 256 * iand(int(b(2)), 255)
    end function le16

    !> Command-line argument i.
    function argument(i) result(a)
        integer, intent(in) :: i  !! argument number
        character(len=:), allocatable :: a
        integer :: m
        call get_command_argument(i, length=m)
        allocate(character(len=m) :: a)
        call get_command_argument(i, a)
    end function argument

end program bench
