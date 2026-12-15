!> Benchmark of fortzip (https://github.com/lazy-fortran/fortzip), run by
!> test/bench/bench.py after example/bench.f90, with the same operations.
!>
!> Usage: fortzip-bench OUTDIR FILE
!>
!> fortzip works on arrays in memory, so file reads and writes are part of
!> the times where zip-fortran's include them. Prints one line per
!> measurement, `name seconds bytes_in bytes_out`:
!>  * crc32: crc32 over FILE held in memory
!>  * write_N: read FILE, zip_add at level N, zip_finish, write
!>    OUTDIR/fortzip_N.zip
!>  * read_N: read that archive, zip_open, zip_read (inflate and CRC check)
!>  * extract_N: the same, then write OUTDIR/fortzip_N.out
!>  * decompress_N: inflate_raw on the raw compressed data of
!>    OUTDIR/bench_N.zip (written by example/bench.f90), held in memory
!> Each is the fastest of 3 runs.
program fortzip_bench
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64, output_unit
    use fortzip, only: crc32, inflate_raw, zip_archive_t, zip_writer_t, zip_open, zip_read, &
                       zip_add, zip_finish, ZIP_OK
    implicit none

    integer, parameter :: repeats = 3
    integer, parameter :: levels(*) = [1, 6, 9]
    character(len=:), allocatable :: outdir, file, zipname, outname
    integer(int8), allocatable :: data(:), bytes(:), out(:), raw(:)
    type(zip_archive_t) :: arc
    type(zip_writer_t) :: w
    integer(int64) :: n, csize
    integer(int32) :: crc
    real(real64) :: t, best
    integer :: k, r, lev, status
    character(len=8) :: tag

    if (command_argument_count() /= 2) error stop 'usage: fortzip-bench OUTDIR FILE'
    outdir = argument(1)
    file = argument(2)

    data = read_file(file)
    n = size(data, kind=int64)
    best = huge(1.0_real64)
    crc = 0
    do r = 1, repeats
        t = now()
        crc = crc32(data, crc)     ! chained, so the call cannot be optimized away
        best = min(best, now() - t)
    end do
    if (crc == 1) print *, crc
    call report('crc32', best, n, n)
    deallocate(data)

    do k = 1, size(levels)
        lev = levels(k)
        write(tag, '(i0)') lev
        zipname = outdir//'/fortzip_'//trim(tag)//'.zip'
        outname = outdir//'/fortzip_'//trim(tag)//'.out'

        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            w = zip_writer_t()
            data = read_file(file)
            call zip_add(w, 'data', data, level=lev)
            call zip_finish(w, bytes)
            call write_file(zipname, bytes)
            best = min(best, now() - t)
            deallocate(data, bytes)
        end do
        call zip_open(read_file(zipname), arc, status)
        if (status /= ZIP_OK) error stop 'zip_open failed'
        csize = arc%entries(1)%csize
        call report('write_'//trim(tag), best, n, csize)

        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            call zip_open(read_file(zipname), arc, status)
            if (status == ZIP_OK) call zip_read(arc, 1, out, status)
            best = min(best, now() - t)
            if (status /= ZIP_OK .or. size(out, kind=int64) /= n) error stop 'zip_read failed'
            deallocate(out)
        end do
        call report('read_'//trim(tag), best, csize, n)

        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            call zip_open(read_file(zipname), arc, status)
            if (status == ZIP_OK) call zip_read(arc, 1, out, status)
            if (status == ZIP_OK) call write_file(outname, out)
            best = min(best, now() - t)
            if (status /= ZIP_OK) error stop 'extraction failed'
            deallocate(out)
        end do
        call report('extract_'//trim(tag), best, csize, n)

        raw = raw_entry(outdir//'/bench_'//trim(tag)//'.zip')
        best = huge(1.0_real64)
        do r = 1, repeats
            t = now()
            call inflate_raw(raw, out, status)
            best = min(best, now() - t)
            if (status /= ZIP_OK .or. size(out, kind=int64) /= n) error stop 'inflate_raw failed'
            deallocate(out)
        end do
        call report('decompress_'//trim(tag), best, size(raw, kind=int64), n)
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

    !> The whole of a file.
    function read_file(name) result(b)
        character(len=*), intent(in) :: name  !! the file
        integer(int8), allocatable :: b(:)
        integer :: u
        integer(int64) :: m
        open(newunit=u, file=name, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=u, size=m)
        allocate(b(m))
        read(u) b
        close(u)
    end function read_file

    !> Write a file, replacing it.
    subroutine write_file(name, b)
        character(len=*), intent(in) :: name  !! the file
        integer(int8), intent(in) :: b(:)  !! its contents
        integer :: u
        open(newunit=u, file=name, status='replace', access='stream', form='unformatted', action='write')
        write(u) b
        close(u)
    end subroutine write_file

    !> The compressed data of the first entry of a one-entry archive: it
    !> follows the local header (30 bytes, the name and the extra field);
    !> its size is in the central directory.
    function raw_entry(name) result(b)
        character(len=*), intent(in) :: name  !! the archive
        integer(int8), allocatable :: b(:)
        integer(int8), allocatable :: whole(:)
        type(zip_archive_t) :: a
        integer(int64) :: start
        integer :: st
        whole = read_file(name)
        call zip_open(whole, a, st)
        if (st /= ZIP_OK) error stop 'cannot open '//name
        start = 31 + le16(whole(27:28)) + le16(whole(29:30))
        b = whole(start:start + a%entries(1)%csize - 1)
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

end program fortzip_bench
