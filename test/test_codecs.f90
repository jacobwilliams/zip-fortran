!> Coding whole arrays in memory (`zip_codecs`), and the stream pieces it
!> uses: `array_source` and `memory_sink%reserve`/`take`.
module test_codecs
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_OK, ZIP_ERR_FORMAT, ZIP_ERR_CRC
    use zip_bytes, only: to_int8
    use zip_stream, only: array_source, memory_source, memory_sink
    use zip_zstd_decode, only: zstd_decompress
    use zip_fortran, only: zstd_compress_bytes, zstd_decompress_bytes, deflate_bytes, inflate_bytes
    use fixture_data, only: fixture, big_data
    implicit none
    private

    public :: collect_codecs_tests

contains

    !> Collect the tests of coding arrays in memory.
    subroutine collect_codecs_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('array-source', test_array_source), &
            new_unittest('sink-reserve-take', test_reserve_take), &
            new_unittest('zstd-round-trip', test_zstd_round_trip), &
            new_unittest('zstd-libzstd-frames', test_zstd_fixtures), &
            new_unittest('zstd-expected-size', test_zstd_expected), &
            new_unittest('zstd-errors', test_zstd_errors), &
            new_unittest('deflate-round-trip', test_deflate_round_trip), &
            new_unittest('inflate-errors', test_inflate_errors) ]
    end subroutine collect_codecs_tests

    ! --- helpers ---------------------------------------------------------------

    !> Whole contents of a file, as bytes.
    function read_file_bytes(path) result(b)
        character(len=*), intent(in) :: path  !! file to read
        integer(int8), allocatable :: b(:)
        integer :: u, n
        open(newunit=u, file=path, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=u, size=n)
        allocate(b(n))
        if (n > 0) read(u) b
        close(u)
    end function read_file_bytes

    !> Test data of n bytes: 0 is compressible (repeating text-like), 1 is
    !> pseudo-random, 2 is half of each.
    function sample(n, kind) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer, intent(in) :: kind  !! 0, 1 or 2
        integer(int8), allocatable :: b(:)
        integer(int64) :: x
        integer :: i
        allocate(b(n))
        x = 12345
        do i = 1, n
            x = mod(x * 48271_int64, 2147483647_int64)
            if (kind == 1 .or. (kind == 2 .and. i > n / 2)) then
                b(i) = to_int8(int(iand(shiftr(x, 7), 255_int64), int32))
            else
                b(i) = to_int8(int(97 + mod(i / 7 + mod(x, 3_int64), 26_int64), int32))
            end if
        end do
    end function sample

    !> What the streaming decoder makes of `frames`.
    function stream_decode(frames) result(b)
        integer(int8), intent(in) :: frames(:)  !! zstd frames
        integer(int8), allocatable :: b(:)
        type(memory_source) :: src
        type(memory_sink) :: snk
        type(zip_error) :: err
        src%data = frames
        call zstd_decompress(src, snk, err)
        b = snk%bytes()
    end function stream_decode

    ! --- tests -----------------------------------------------------------------

    !> An array_source reads the caller's array in pieces, then reports the end.
    subroutine test_array_source(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), target :: data(10)
        integer(int8) :: buf(4)
        type(array_source) :: src
        type(zip_error) :: err
        integer :: n, i
        data = [(int(i, int8), i = 1, 10)]
        call src%read(buf, n, err)
        call check(error, n, 0, 'unset source is empty'); if (allocated(error)) return
        src%data => data
        call src%read(buf, n, err)
        call check(error, n == 4 .and. all(buf == data(1:4)), 'first piece'); if (allocated(error)) return
        call src%read(buf, n, err)
        call src%read(buf, n, err)
        call check(error, n == 2 .and. all(buf(1:2) == data(9:10)), 'last piece'); if (allocated(error)) return
        call src%read(buf, n, err)
        call check(error, n, 0, 'end'); if (allocated(error)) return
        call check(error, err%code, ZIP_OK, 'no error')
    end subroutine test_array_source

    !> reserve sizes the storage; take gives exactly what was written,
    !> whether that is the reserved size, less or more.
    subroutine test_reserve_take(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(memory_sink) :: snk
        type(zip_error) :: err
        integer(int8), allocatable :: b(:)
        integer :: k
        integer, parameter :: sizes(3) = [100, 60, 150]
        character(len=8), parameter :: what(3) = [character(len=8) :: 'exact', 'fewer', 'more']
        do k = 1, 3
            call snk%reserve(100_int64, err)
            call snk%put(sample(sizes(k) - 10, 0), err)
            call snk%put(sample(10, 1), err)
            call snk%take(b)
            call check(error, err%code == ZIP_OK .and. size(b) == sizes(k), trim(what(k))//': size')
            if (allocated(error)) return
            call check(error, all(b(1:sizes(k) - 10) == sample(sizes(k) - 10, 0)) .and. &
                       all(b(sizes(k) - 9:) == sample(10, 1)), trim(what(k))//': bytes')
            if (allocated(error)) return
            call check(error, snk%n == 0 .and. .not. allocated(snk%data), trim(what(k))//': sink emptied')
            if (allocated(error)) return
        end do
        call snk%take(b)
        call check(error, size(b), 0, 'take from an empty sink')
    end subroutine test_reserve_take

    !> zstd: sizes from 0 to several blocks, three kinds of data, several
    !> levels, with and without a checksum; the streaming decoder agrees.
    subroutine test_zstd_round_trip(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: sizes(5) = [0, 1, 1000, 131072, 300001], levels(3) = [1, 3, 19]
        integer(int8), allocatable :: data(:), frame(:), back(:)
        type(zip_error) :: err
        integer :: i, k, l
        logical :: chk
        character(len=48) :: what
        do i = 1, size(sizes)
            do k = 0, 2
                data = sample(sizes(i), k)
                do l = 1, size(levels)
                    chk = mod(i + l, 2) == 0
                    write(what, '(a,i0,a,i0,a,i0,a,l1)') 'size ', sizes(i), ' kind ', k, ' level ', levels(l), &
                        ' checksum ', chk
                    call zstd_compress_bytes(data, frame, levels(l), err, checksum=chk)
                    call check(error, err%code, ZIP_OK, 'compress '//trim(what)); if (allocated(error)) return
                    call zstd_decompress_bytes(frame, back, err)
                    call check(error, err%code, ZIP_OK, 'decompress '//trim(what)); if (allocated(error)) return
                    call check(error, size(back) == size(data), 'size '//trim(what)); if (allocated(error)) return
                    call check(error, all(back == data), 'bytes '//trim(what)); if (allocated(error)) return
                    back = stream_decode(frame)
                    call check(error, size(back) == size(data), 'streaming '//trim(what)); if (allocated(error)) return
                end do
            end do
        end do
    end subroutine test_zstd_round_trip

    !> Frames from libzstd, with and without a content size, and several
    !> frames in a row, decode as with the streaming decoder.
    subroutine test_zstd_fixtures(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=*), parameter :: names(5) = [character(len=17) :: 'big_no_size.zst', 'multi.zst', &
            'random.zst', 'text_level19.zst', 'text_window10.zst']
        integer(int8), allocatable :: frames(:), back(:), ref(:)
        type(zip_error) :: err
        integer :: i
        do i = 1, size(names)
            frames = read_file_bytes(fixture('zstd/'//trim(names(i))))
            ref = stream_decode(frames)
            call zstd_decompress_bytes(frames, back, err)
            call check(error, err%code, ZIP_OK, trim(names(i))); if (allocated(error)) return
            call check(error, size(back) == size(ref), trim(names(i))//': size'); if (allocated(error)) return
            call check(error, all(back == ref), trim(names(i))//': bytes'); if (allocated(error)) return
        end do
    end subroutine test_zstd_fixtures

    !> A wrong `expected` only changes how the output is allocated.
    subroutine test_zstd_expected(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: data(:), frame(:), back(:)
        type(zip_error) :: err
        integer(int64), parameter :: guesses(4) = [0_int64, 1000_int64, 200000_int64, 999999_int64]
        integer :: i
        data = big_data()
        call zstd_compress_bytes(data, frame, 3, err)
        do i = 1, size(guesses)
            call zstd_decompress_bytes(frame, back, err, expected=guesses(i))
            call check(error, err%code, ZIP_OK, 'status'); if (allocated(error)) return
            call check(error, size(back) == size(data), 'size'); if (allocated(error)) return
            call check(error, all(back == data), 'bytes'); if (allocated(error)) return
        end do
    end subroutine test_zstd_expected

    !> Damaged input gives its error and an empty output; a header claiming
    !> a huge content size does not allocate it.
    subroutine test_zstd_errors(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: back(:), frame(:)
        type(zip_error) :: err
        call zstd_decompress_bytes(read_file_bytes(fixture('bad/zstd_bad_checksum.zst')), back, err)
        call check(error, err%code == ZIP_ERR_CRC .and. size(back) == 0, 'bad checksum'); if (allocated(error)) return
        err = zip_error()
        call zstd_decompress_bytes(read_file_bytes(fixture('bad/zstd_truncated.zst')), back, err)
        call check(error, err%code == ZIP_ERR_FORMAT .and. size(back) == 0, 'truncated'); if (allocated(error)) return
        ! Magic, then single segment with an 8-byte content size of 2**60, then a raw last
        ! block of 1 byte. Allocating the claimed size would fail; the window is refused.
        frame = [int(z'28', int8), int(z'B5', int8), int(z'2F', int8), int(z'FD', int8), int(z'E0', int8), &
                 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, int(z'10', int8), &
                 int(z'09', int8), 0_int8, 0_int8, 65_int8]
        err = zip_error()
        call zstd_decompress_bytes(frame, back, err)
        call check(error, err%code /= ZIP_OK .and. size(back) == 0, 'huge claimed size')
        if (allocated(error)) return
        err = zip_error()
        call zstd_decompress_bytes([integer(int8) ::], back, err)
        call check(error, err%code == ZIP_OK .and. size(back) == 0, 'no input')
    end subroutine test_zstd_errors

    !> DEFLATE: every kind of data at several levels, with and without the
    !> expected size.
    subroutine test_deflate_round_trip(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: sizes(4) = [0, 1, 1000, 300001], levels(4) = [0, 1, 6, 9]
        integer(int8), allocatable :: data(:), stream(:), back(:)
        type(zip_error) :: err
        integer :: i, k, l
        character(len=40) :: what
        do i = 1, size(sizes)
            do k = 0, 2
                data = sample(sizes(i), k)
                do l = 1, size(levels)
                    write(what, '(a,i0,a,i0,a,i0)') 'size ', sizes(i), ' kind ', k, ' level ', levels(l)
                    call deflate_bytes(data, stream, levels(l), err)
                    call check(error, err%code, ZIP_OK, 'deflate '//trim(what)); if (allocated(error)) return
                    if (mod(l, 2) == 0) then
                        call inflate_bytes(stream, back, err, expected=size(data, kind=int64))
                    else
                        call inflate_bytes(stream, back, err)
                    end if
                    call check(error, err%code, ZIP_OK, 'inflate '//trim(what)); if (allocated(error)) return
                    call check(error, size(back) == size(data), 'size '//trim(what)); if (allocated(error)) return
                    call check(error, all(back == data), 'bytes '//trim(what)); if (allocated(error)) return
                end do
            end do
        end do
    end subroutine test_deflate_round_trip

    !> A damaged DEFLATE stream gives an error and an empty output.
    subroutine test_inflate_errors(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: back(:)
        type(zip_error) :: err
        ! Block type 3 is reserved.
        call inflate_bytes([int(z'07', int8), 0_int8], back, err, expected=100_int64)
        call check(error, err%code /= ZIP_OK .and. size(back) == 0, 'reserved block type')
    end subroutine test_inflate_errors

end module test_codecs
