!> Benchmark of the public API, run by test/bench/bench.py (`pixi run -e py bench`).
!>
!> Usage: bench OUTDIR FILE
!>
!> Prints one line per measurement, `name seconds bytes_in bytes_out`:
!>  * crc32: crc32_update over FILE held in memory
!>  * write_N: add_file(FILE, level=N) into OUTDIR/bench_N.zip, including close
!>  * read_N: test() of that archive (inflate and CRC check, nothing written)
!>  * extract_N: extract to OUTDIR/bench_N.out
!>  * zwrite_N, zread_N, zextract_N: the same with method=zip_method_zstd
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
    integer(int8), allocatable :: data(:)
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
