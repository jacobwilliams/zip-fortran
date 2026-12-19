!> DEFLATE compressor: round trips through the decoder, at every level.
!> (Interoperability with zlib is checked by `pixi run -e py interop`.)
module test_deflate
    use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_OK, ZIP_ERR_ARGUMENT
    use zip_bytes, only: to_int8
    use zip_stream, only: memory_source, memory_sink
    use zip_deflate, only: deflate
    use zip_inflate, only: inflate
    implicit none
    private

    public :: collect_deflate_tests

contains

    !> Collect the compressor tests.
    subroutine collect_deflate_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('round-trip-small', test_small), &
            new_unittest('round-trip-runs', test_runs), &
            new_unittest('round-trip-short-periods', test_short_periods), &
            new_unittest('round-trip-text', test_text), &
            new_unittest('round-trip-random', test_random), &
            new_unittest('round-trip-window-sizes', test_window_sizes), &
            new_unittest('round-trip-buffer-sizes', test_buffer_sizes), &
            new_unittest('round-trip-buffer-full-stored', test_buffer_full_stored), &
            new_unittest('round-trip-large', test_large), &
            new_unittest('compresses', test_compresses), &
            new_unittest('bad-level', test_bad_level) ]
    end subroutine collect_deflate_tests

    !> Deterministic pseudo-random bytes (all 256 values).
    function random_bytes(n, seed) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer, intent(in) :: seed  !! seed; equal seeds give equal sequences
        integer(int8), allocatable :: b(:)
        integer(int64) :: x
        integer :: i
        allocate(b(n))
        x = seed
        do i = 1, n
            x = iand(x * 6364136223846793005_int64 + 1442695040888963407_int64, huge(0_int64))
            b(i) = to_int8(int(shiftr(x, 40), int32))
        end do
    end function random_bytes

    !> English-like text: words drawn pseudo-randomly from a small vocabulary.
    function text_bytes(n, seed) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer, intent(in) :: seed  !! seed; equal seeds give equal sequences
        integer(int8), allocatable :: b(:)
        character(len=*), parameter :: words = 'the of and to in is was that for it with as his on be at by &
            &had are but from or have an they which one you were her all she there would zip deflate fortran '
        integer(int64) :: x
        integer :: i, k, p, starts(64), nw
        nw = 0
        p = 1
        do k = 1, len(words)
            if (words(k:k) == ' ') then
                nw = nw + 1
                starts(nw) = p
                p = k + 1
            end if
        end do
        allocate(b(n))
        x = seed
        i = 0
        do while (i < n)
            x = iand(x * 6364136223846793005_int64 + 1442695040888963407_int64, huge(0_int64))
            k = int(mod(shiftr(x, 33), int(nw, int64))) + 1
            p = starts(k)
            do while (i < n)
                i = i + 1
                b(i) = to_int8(iachar(words(p:p)))
                if (words(p:p) == ' ') exit
                p = p + 1
            end do
        end do
    end function text_bytes

    !> Compress `data` at `level`, decompress it, and check it is unchanged.
    !> Returns the compressed size (or -1 after a failure).
    integer(int64) function round_trip(data, level, error, stream) result(csize)
        integer(int8), intent(in) :: data(:)  !! original data
        integer, intent(in) :: level  !! compression level
        type(error_type), allocatable, intent(inout) :: error  !! set if the round trip fails
        integer(int8), allocatable, intent(out), optional :: stream(:)  !! receives the compressed stream
        type(memory_source) :: src, csrc
        type(memory_sink) :: comp, out
        type(zip_error) :: err
        character(len=40) :: what
        integer(int8), allocatable :: back(:)

        csize = -1
        write(what, '(a,i0,a,i0)') 'size ', size(data), ' level ', level
        src%data = data
        call deflate(src, comp, level, err)
        if (.not. err%ok()) then
            call test_failed(error, trim(what)//': deflate: '//err%message); return
        end if
        csrc%data = comp%bytes()
        if (present(stream)) stream = csrc%data
        call inflate(csrc, out, err)
        if (.not. err%ok()) then
            call test_failed(error, trim(what)//': inflate: '//err%message); return
        end if
        back = out%bytes()
        if (size(back) /= size(data)) then
            call test_failed(error, trim(what)//': length changed'); return
        end if
        if (any(back /= data)) then
            call test_failed(error, trim(what)//': data changed'); return
        end if
        csize = comp%n
    end function round_trip

    !> Empty input, single bytes and tiny inputs at every level.
    subroutine test_small(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8) :: none(0)
        integer :: level, n
        integer(int64) :: c
        do level = 0, 9
            c = round_trip(none, level, error); if (allocated(error)) return
            do n = 1, 10
                c = round_trip(random_bytes(n, n), level, error); if (allocated(error)) return
            end do
            c = round_trip(to_int8([97, 98, 99, 97, 98, 99, 97, 98, 99]), level, error)
            if (allocated(error)) return
        end do
    end subroutine test_small

    !> Long runs of one byte (overlapping matches at distance 1).
    subroutine test_runs(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer :: level
        integer(int64) :: c
        allocate(b(300000), source=7_int8)
        do level = 0, 9
            c = round_trip(b, level, error); if (allocated(error)) return
        end do
        b(1:300000:1000) = 9_int8
        do level = 1, 9
            c = round_trip(b, level, error); if (allocated(error)) return
        end do
    end subroutine test_runs

    !> Repeats with periods 1 to 9 and many lengths (matches at short distances,
    !> which inflate copies in 8-byte chunks), over 200 KB so that matches also
    !> land at the inflate window's wrap-around.
    subroutine test_short_periods(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:), noise(:)
        integer :: n, p, run, k, j, level
        integer(int64) :: c
        allocate(b(200000))
        noise = random_bytes(size(b), 5)
        n = 0
        j = 0
        do while (n < size(b))
            j = j + 1
            p = mod(j, 9) + 1
            run = mod(j * 37, 300) + 3
            ! A fresh pattern of period p, then copies of it, then a little noise.
            do k = 1, min(run, size(b) - n)
                if (k <= p) then
                    b(n + k) = noise(n + k)
                else
                    b(n + k) = b(n + k - p)
                end if
            end do
            n = min(n + run, size(b))
            do k = 1, min(3, size(b) - n)
                b(n + k) = noise(n + k)
            end do
            n = min(n + 3, size(b))
        end do
        do level = 1, 9, 4
            c = round_trip(b, level, error); if (allocated(error)) return
        end do
    end subroutine test_short_periods

    !> Text at every level.
    subroutine test_text(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer :: level
        integer(int64) :: c
        b = text_bytes(150000, 11)
        do level = 0, 9
            c = round_trip(b, level, error); if (allocated(error)) return
        end do
    end subroutine test_text

    !> Incompressible data at every level.
    subroutine test_random(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer :: level
        integer(int64) :: c
        b = random_bytes(100000, 3)
        do level = 0, 9
            c = round_trip(b, level, error); if (allocated(error)) return
            call check(error, c <= size(b) + size(b) / 1000 + 64, 'random data must not expand much')
            if (allocated(error)) return
        end do
    end subroutine test_random

    !> Sizes around the window, stored-block and buffer boundaries.
    subroutine test_window_sizes(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: sizes(*) = [258, 259, 32767, 32768, 32769, 65274, 65535, 65536, 65537, 131072]
        integer(int8), allocatable :: b(:)
        integer :: i, level
        integer(int64) :: c
        do i = 1, size(sizes)
            b = text_bytes(sizes(i), i)
            do level = 0, 9, 3
                c = round_trip(b, level, error); if (allocated(error)) return
            end do
        end do
    end subroutine test_window_sizes

    !> Streams that end with the output buffer (64 KiB) exactly full before the
    !> last bits are written: those of 65537 to 65540 bytes.
    subroutine test_buffer_sizes(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: out_size = 65536
        integer(int8), allocatable :: b(:)
        integer :: n
        integer(int64) :: c
        logical :: seen(4)  ! stream sizes out_size + 1 to out_size + 4
        ! 64 values, all as likely: the stream grows by about 6 bits per byte.
        b = iand(random_bytes(87100, 11), 63_int8)
        seen = .false.
        do n = 87000, size(b)
            c = round_trip(b(1:n), 1, error); if (allocated(error)) return
            if (c > out_size .and. c <= out_size + 4) seen(c - out_size) = .true.
        end do
        call check(error, all(seen), 'no stream of the sizes to test: change the data')
    end subroutine test_buffer_sizes

    !> A stored block that starts with the output buffer (64 KiB) exactly
    !> full. Its header went past the end of the buffer, and the rest of the
    !> block was then copied from the wrong place: a corrupt stream, with no
    !> error reported.
    subroutine test_buffer_full_stored(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: out_size = 65536
        integer(int8), allocatable :: r(:), b(:), stream(:)
        integer :: n, p
        integer(int64) :: c
        logical :: seen
        ! n bytes of 64 values (compressed), then random bytes (the last block
        ! is stored): where that block starts depends on n.
        r = random_bytes(98304, 12)
        seen = .false.
        do n = 71400, 71500
            b = r
            b(1:n) = iand(b(1:n), 63_int8)
            c = round_trip(b, 1, error, stream); if (allocated(error)) return
            ! The block's length and its complement follow the full buffer, after
            ! the bits (at most 4 bytes) that were not yet in it.
            do p = out_size, out_size + 4
                if (all(stream(p + 3:p + 4) == not(stream(p + 1:p + 2)))) seen = .true.
            end do
        end do
        call check(error, seen, 'no stored block starts at a full buffer: change the data')
    end subroutine test_buffer_full_stored

    !> A megabyte mixing text, runs and random data (many blocks and window slides).
    subroutine test_large(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer(int64) :: c
        integer :: level
        b = [text_bytes(400000, 5), random_bytes(200000, 6), text_bytes(100000, 5), &
             [(7_int8, level = 1, 100000)], random_bytes(50000, 8), text_bytes(200000, 9)]
        do level = 1, 9, 4
            c = round_trip(b, level, error); if (allocated(error)) return
        end do
    end subroutine test_large

    !> Compression actually happens, and higher levels are not worse.
    subroutine test_compresses(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer(int64) :: c1, c6, c9
        b = text_bytes(200000, 21)
        c1 = round_trip(b, 1, error); if (allocated(error)) return
        c6 = round_trip(b, 6, error); if (allocated(error)) return
        c9 = round_trip(b, 9, error); if (allocated(error)) return
        call check(error, c1 < size(b) / 2, 'level 1 should at least halve text'); if (allocated(error)) return
        call check(error, c6 <= c1 .and. c9 <= c6 + c6 / 100, 'higher levels should not be worse')
    end subroutine test_compresses

    !> Levels outside 0..9 are rejected.
    subroutine test_bad_level(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(memory_source) :: src
        type(memory_sink) :: snk
        type(zip_error) :: err
        allocate(src%data(3), source=1_int8)
        call deflate(src, snk, 10, err)
        call check(error, err%code, ZIP_ERR_ARGUMENT, 'level 10')
    end subroutine test_bad_level

end module test_deflate
