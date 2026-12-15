!> Zstandard: XXH64, the decoder on frames made by libzstd (committed
!> fixtures, see test/fixtures/make_fixtures.py), damaged frames, and
!> round trips through the encoder at every level.
!> (Interoperability with libzstd is checked by `pixi run -e py interop`.)
module test_zstd
    use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_OK, ZIP_ERR_FORMAT, ZIP_ERR_UNSUPPORTED, ZIP_ERR_ARGUMENT, ZIP_ERR_CRC
    use zip_bytes, only: to_int8, string_to_bytes
    use zip_stream, only: memory_source, memory_sink
    use zip_xxhash64, only: xxh64, xxh64_state
    use zip_zstd_encode, only: zstd_compress
    use zip_zstd_decode, only: zstd_decompress
    use fixture_data, only: fixture, big_data, binary_data, hello_text
    implicit none
    private

    public :: collect_zstd_tests

contains

    !> Collect the Zstandard tests.
    subroutine collect_zstd_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('xxh64-vectors', test_xxh64), &
            new_unittest('xxh64-streaming', test_xxh64_streaming), &
            new_unittest('decode-libzstd-frames', test_decode_fixtures), &
            new_unittest('decode-no-content-size', test_decode_no_size), &
            new_unittest('decode-multiple-frames', test_decode_multi), &
            new_unittest('decode-damaged-frames', test_decode_bad), &
            new_unittest('decode-truncated-every-length', test_truncated), &
            new_unittest('decode-corrupted-bytes', test_corrupted), &
            new_unittest('round-trip-small', test_small), &
            new_unittest('round-trip-every-level', test_levels), &
            new_unittest('round-trip-short-periods', test_short_periods), &
            new_unittest('round-trip-streamed', test_streamed), &
            new_unittest('compresses', test_compresses), &
            new_unittest('content-size-mismatch', test_size_mismatch), &
            new_unittest('bad-level', test_bad_level) ]
    end subroutine collect_zstd_tests

    ! ------------------------------------------------------------------------
    ! helpers
    ! ------------------------------------------------------------------------

    !> Whole contents of a file, as bytes.
    function read_file_bytes(path) result(b)
        character(len=*), intent(in) :: path  !! file to read
        integer(int8), allocatable :: b(:)
        integer :: iunit, n
        open(newunit=iunit, file=path, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=iunit, size=n)
        allocate(b(n))
        if (n > 0) read(iunit) b
        close(iunit)
    end function read_file_bytes

    !> Decompress `frames`; return the output and the error.
    subroutine decode(frames, out, err)
        integer(int8), intent(in) :: frames(:)  !! compressed data
        integer(int8), allocatable, intent(out) :: out(:)  !! decompressed data
        type(zip_error), intent(out) :: err  !! error from the decoder
        type(memory_source) :: src
        type(memory_sink) :: snk
        src%data = frames
        call zstd_decompress(src, snk, err)
        out = snk%bytes()
    end subroutine decode

    !> Compress `data` at `level`; the size is declared unless `streamed`
    !> (which adds a checksum instead).
    subroutine encode(data, level, frame, err, streamed)
        integer(int8), intent(in) :: data(:)  !! uncompressed data
        integer, intent(in) :: level  !! compression level
        integer(int8), allocatable, intent(out) :: frame(:)  !! the frame
        type(zip_error), intent(out) :: err  !! error from the encoder
        logical, intent(in), optional :: streamed  !! size unknown, with a checksum
        type(memory_source) :: src
        type(memory_sink) :: snk
        logical :: s
        s = .false.
        if (present(streamed)) s = streamed
        src%data = data
        if (s) then
            call zstd_compress(src, snk, level, err, checksum=.true.)
        else
            call zstd_compress(src, snk, level, err, content_size=size(data, kind=int64))
        end if
        frame = snk%bytes()
    end subroutine encode

    !> Compress and decompress `data`; fail with `what` unless it comes back unchanged.
    subroutine round_trip(error, data, level, what, streamed, csize)
        type(error_type), allocatable, intent(inout) :: error  !! set if the test fails
        integer(int8), intent(in) :: data(:)  !! test data
        integer, intent(in) :: level  !! compression level
        character(len=*), intent(in) :: what  !! description for failure messages
        logical, intent(in), optional :: streamed  !! size unknown, with a checksum
        integer, intent(out), optional :: csize  !! compressed size
        integer(int8), allocatable :: frame(:), out(:)
        type(zip_error) :: err
        character(len=12) :: lv
        write(lv, '(a,i0)') ' level ', level
        call encode(data, level, frame, err, streamed)
        if (.not. err%ok()) then
            call test_failed(error, what//trim(lv)//': compress: '//err%message); return
        end if
        if (present(csize)) csize = size(frame)
        call decode(frame, out, err)
        if (.not. err%ok()) then
            call test_failed(error, what//trim(lv)//': decompress: '//err%message); return
        end if
        call check(error, size(out) == size(data), what//trim(lv)//': size')
        if (allocated(error)) return
        call check(error, all(out == data), what//trim(lv)//': contents')
    end subroutine round_trip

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
            x = mod(x * 48271_int64, 2147483647_int64)
            b(i) = to_int8(int(iand(shiftr(x, 7), 255_int64), int32))
        end do
    end function random_bytes

    !> English-like text: words drawn pseudo-randomly from a small vocabulary,
    !> with numbers mixed in so that matches have varied lengths and offsets.
    function text_bytes(n, seed) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer, intent(in) :: seed  !! seed; equal seeds give equal sequences
        integer(int8), allocatable :: b(:)
        character(len=*), parameter :: words = 'the of and to in is was that for it with as his on be at by &
            &had are but from or have an they which one you were her all she there would zip zstd fortran '
        integer(int64) :: x
        integer :: i, k, p, starts(64), nw, w
        character(len=12) :: num
        nw = 0
        p = 1
        do k = 1, len(words)
            if (words(k:k) == ' ') then
                nw = nw + 1
                starts(nw) = p
                p = k + 1
            end if
        end do
        starts(nw + 1) = p
        allocate(b(n))
        x = seed
        i = 0
        do while (i < n)
            x = mod(x * 48271_int64, 2147483647_int64)
            w = int(mod(x, int(nw, int64))) + 1
            if (mod(x, 13_int64) == 0) then
                write(num, '(i0,a)') mod(x, 100000_int64), ' '
                call put(trim(num)//' ')
            else
                call put(words(starts(w):starts(w + 1) - 1))
            end if
        end do
    contains
        !> Append s to b, as far as it fits.
        subroutine put(s)
            character(len=*), intent(in) :: s  !! text to add
            integer :: j
            do j = 1, len(s)
                if (i >= n) return
                i = i + 1
                b(i) = int(iachar(s(j:j)), int8)
            end do
        end subroutine put
    end function text_bytes

    ! ------------------------------------------------------------------------
    ! XXH64
    ! ------------------------------------------------------------------------

    !> Hash of a string as a 16-digit lowercase hex string.
    function hex64(s, seed) result(h)
        character(len=*), intent(in) :: s  !! the data
        integer(int64), intent(in) :: seed  !! the seed
        character(len=16) :: h
        write(h, '(z16.16)') xxh64(string_to_bytes(s), seed)
        h = lower(h)
    end function hex64

    !> Lowercase of a hex string.
    pure function lower(s) result(t)
        character(len=*), intent(in) :: s  !! the string
        character(len=len(s)) :: t
        integer :: k
        t = s
        do k = 1, len(s)
            if (s(k:k) >= 'A' .and. s(k:k) <= 'F') t(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lower

    !> Bytes (i*7+3) mod 256, i = 0..n-1.
    pure function pattern(n) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer(int8), allocatable :: b(:)
        integer :: i
        allocate(b(n))
        do i = 0, n - 1
            b(i + 1) = to_int8(mod(i * 7 + 3, 256))
        end do
    end function pattern

    !> Known XXH64 values (computed with the reference xxhash.h).
    subroutine test_xxh64(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=16) :: h
        call check(error, hex64('', 0_int64), 'ef46db3751d8e999', 'empty'); if (allocated(error)) return
        call check(error, hex64('a', 0_int64), 'd24ec4f1a98c6e5b', '"a"'); if (allocated(error)) return
        call check(error, hex64('abc', 0_int64), '44bc2cf5ad770999', '"abc"'); if (allocated(error)) return
        call check(error, hex64(hello_text(), 0_int64), '406be5a7b68ef9f1', 'hello'); if (allocated(error)) return
        call check(error, hex64('0123456789012345678901234567890123456789', 0_int64), 'ca6fc80cbde1a931', '40 digits')
        if (allocated(error)) return
        write(h, '(z16.16)') xxh64(pattern(1000), 0_int64)
        call check(error, lower(h), '5f235fa033f1a3fb', '1000 bytes'); if (allocated(error)) return
        write(h, '(z16.16)') xxh64(pattern(1000), 12345_int64)
        call check(error, lower(h), '365c39a0c5a4c88e', '1000 bytes, seed 12345'); if (allocated(error)) return
        write(h, '(z16.16)') xxh64(pattern(31), 1_int64)
        call check(error, lower(h), 'aaca4e41ffcae21c', '31 bytes, seed 1')
    end subroutine test_xxh64

    !> Hashing in pieces of any size gives the one-shot hash.
    subroutine test_xxh64_streaming(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(xxh64_state) :: st
        integer(int8), allocatable :: b(:)
        integer :: piece, k
        b = pattern(1000)
        do piece = 1, 70, 3
            call st%reset(7_int64)
            k = 1
            do while (k <= size(b))
                call st%update(b(k:min(k + piece - 1, size(b))))
                k = k + piece
            end do
            call check(error, st%digest() == xxh64(b, 7_int64), 'pieces of any size')
            if (allocated(error)) return
        end do
    end subroutine test_xxh64_streaming

    ! ------------------------------------------------------------------------
    ! decoder
    ! ------------------------------------------------------------------------

    !> Frames made by libzstd at several levels (all with checksums, which
    !> the decoder verifies) decode to the right size.
    subroutine test_decode_fixtures(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=*), parameter :: names(5) = [character(len=17) :: 'text_level1.zst', 'text_level19.zst', &
                                                   'text_window10.zst', 'random.zst', 'repeat.zst']
        integer, parameter :: sizes(5) = [134222, 134222, 30000, 20000, 1000000]
        integer(int8), allocatable :: out(:)
        type(zip_error) :: err
        integer :: i
        do i = 1, size(names)
            call decode(read_file_bytes(fixture('zstd/'//trim(names(i)))), out, err)
            if (.not. err%ok()) then
                call test_failed(error, trim(names(i))//': '//err%message); return
            end if
            call check(error, size(out), sizes(i), trim(names(i))//': size'); if (allocated(error)) return
        end do
        call check(error, all(out == int(iachar('a'), int8)), 'repeat.zst contents')
    end subroutine test_decode_fixtures

    !> A frame without content size or checksum.
    subroutine test_decode_no_size(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: out(:), expected(:)
        type(zip_error) :: err
        call decode(read_file_bytes(fixture('zstd/big_no_size.zst')), out, err)
        call check(error, err%code, ZIP_OK, 'status'); if (allocated(error)) return
        expected = big_data()
        call check(error, size(out) == size(expected), 'size'); if (allocated(error)) return
        call check(error, all(out == expected), 'contents')
    end subroutine test_decode_no_size

    !> Frames, a skippable frame and an empty frame, one after another.
    subroutine test_decode_multi(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: out(:), expected(:)
        type(zip_error) :: err
        call decode(read_file_bytes(fixture('zstd/multi.zst')), out, err)
        call check(error, err%code, ZIP_OK, 'status'); if (allocated(error)) return
        expected = [string_to_bytes(hello_text()), binary_data()]
        call check(error, size(out) == size(expected), 'size'); if (allocated(error)) return
        call check(error, all(out == expected), 'contents')
    end subroutine test_decode_multi

    !> Each damaged frame gives its specific error.
    subroutine test_decode_bad(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=*), parameter :: names(6) = [character(len=22) :: 'zstd_bad_checksum.zst', &
            'zstd_truncated.zst', 'zstd_bad_magic.zst', 'zstd_reserved_bit.zst', 'zstd_dictionary.zst', &
            'zstd_huge_window.zst']
        integer, parameter :: codes(6) = [ZIP_ERR_CRC, ZIP_ERR_FORMAT, ZIP_ERR_FORMAT, ZIP_ERR_FORMAT, &
                                          ZIP_ERR_UNSUPPORTED, ZIP_ERR_UNSUPPORTED]
        integer(int8), allocatable :: out(:)
        type(zip_error) :: err
        integer :: i
        do i = 1, size(names)
            call decode(read_file_bytes(fixture('bad/'//trim(names(i)))), out, err)
            call check(error, err%code, codes(i), trim(names(i))); if (allocated(error)) return
        end do
        call decode([integer(int8) ::], out, err)
        call check(error, err%code == ZIP_OK .and. size(out) == 0, 'no input: no frames, no output')
    end subroutine test_decode_bad

    !> A frame cut at any length is an error, never a crash. Cuts between
    !> frames are valid input and give the frames before the cut.
    subroutine test_truncated(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: frames(:), out(:), full(:)
        type(zip_error) :: err
        integer :: n, n_ok
        character(len=12) :: what
        frames = read_file_bytes(fixture('zstd/multi.zst'))
        call decode(frames, full, err)
        n_ok = 0
        do n = 1, size(frames) - 1
            call decode(frames(1:n), out, err)
            write(what, '(a,i0)') 'length ', n
            if (err%ok()) then
                n_ok = n_ok + 1
                call check(error, size(out) <= size(full), trim(what)//': size'); if (allocated(error)) return
                call check(error, all(out == full(1:size(out))), trim(what)//': a prefix of the output')
                if (allocated(error)) return
            end if
        end do
        call check(error, n_ok, 3, 'cuts between frames'); if (allocated(error)) return
        frames = read_file_bytes(fixture('zstd/text_window10.zst'))
        do n = 1, size(frames) - 1, 7
            call decode(frames(1:n), out, err)
            write(what, '(a,i0)') 'length ', n
            call check(error, .not. err%ok(), 'text_window10.zst '//trim(what)); if (allocated(error)) return
        end do
    end subroutine test_truncated

    !> Changing any byte of a frame gives an error or some output, never a
    !> crash (run under -fcheck=all by `pixi run test`).
    subroutine test_corrupted(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=*), parameter :: names(2) = [character(len=15) :: 'multi.zst', 'big_no_size.zst']
        integer(int8), parameter :: masks(3) = [int(1, int8), int(16, int8), int(-1, int8)]
        integer(int8), allocatable :: good(:), bad(:), out(:)
        type(zip_error) :: err
        integer :: f, i, k, n_ok
        n_ok = 0
        do f = 1, size(names)
            good = read_file_bytes(fixture('zstd/'//trim(names(f))))
            do i = 1, size(good)
                do k = 1, size(masks)
                    bad = good
                    bad(i) = ieor(bad(i), masks(k))
                    call decode(bad, out, err)
                    if (err%ok()) n_ok = n_ok + 1
                end do
            end do
        end do
        ! Changes to literal bytes of raw blocks go unnoticed without a checksum.
        call check(error, n_ok > 0, 'harness')
    end subroutine test_corrupted

    ! ------------------------------------------------------------------------
    ! encoder
    ! ------------------------------------------------------------------------

    !> Inputs of 0 to 40 bytes, and one repeated byte, at a few levels.
    subroutine test_small(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer :: n, lev
        integer, parameter :: levels(4) = [1, 3, 12, 19]
        do lev = 1, size(levels)
            do n = 0, 40
                b = text_bytes(n, 3)
                call round_trip(error, b, levels(lev), 'text'); if (allocated(error)) return
                call round_trip(error, b, levels(lev), 'streamed text', streamed=.true.)
                if (allocated(error)) return
            end do
            b = spread(0_int8, 1, 300000)
            call round_trip(error, b, levels(lev), 'zeros'); if (allocated(error)) return
        end do
    end subroutine test_small

    !> Every level on text (several blocks), random data and a mix.
    subroutine test_levels(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: text(:), rnd(:), mixed(:)
        integer :: lev
        text = text_bytes(300000, 11)
        rnd = random_bytes(20000, 5)
        mixed = [text(1:50000), rnd, text(1:70000), big_data()]
        do lev = 1, 19
            call round_trip(error, text, lev, 'text'); if (allocated(error)) return
            call round_trip(error, rnd, lev, 'random'); if (allocated(error)) return
            call round_trip(error, mixed, lev, 'mixed'); if (allocated(error)) return
        end do
    end subroutine test_levels

    !> Data repeating with every short period: overlapping matches and
    !> repeat offsets.
    subroutine test_short_periods(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        integer :: period, i
        character(len=12) :: what
        do period = 1, 20
            allocate(b(5000 + period * 37))
            do i = 1, size(b)
                b(i) = to_int8(mod(i * 31, period) + 65)
            end do
            write(what, '(a,i0)') 'period ', period
            call round_trip(error, b, 1, trim(what)); if (allocated(error)) return
            call round_trip(error, b, 5, trim(what)); if (allocated(error)) return
            call round_trip(error, b, 17, trim(what)); if (allocated(error)) return
            deallocate(b)
        end do
    end subroutine test_short_periods

    !> Input of unknown size, longer than the window buffer (the window
    !> slides), with a checksum.
    subroutine test_streamed(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: b(:)
        b = [text_bytes(1000000, 1), random_bytes(300000, 2), text_bytes(1000000, 3)]
        call round_trip(error, b, 1, 'streamed', streamed=.true.); if (allocated(error)) return
        call round_trip(error, b, 2, 'streamed', streamed=.true.); if (allocated(error)) return
        ! Levels 5 and 6 (row match finder, 2 MiB window) slide after about 4 MiB.
        b = [b, text_bytes(2700000, 4)]
        call round_trip(error, b, 5, 'streamed', streamed=.true.); if (allocated(error)) return
        call round_trip(error, b, 6, 'streamed', streamed=.true.)
    end subroutine test_streamed

    !> Text shrinks, more at higher levels; random data grows only by its headers.
    subroutine test_compresses(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: text(:)
        integer :: s1, s3, s19, sr
        text = text_bytes(200000, 9)
        call round_trip(error, text, 1, 'text', csize=s1); if (allocated(error)) return
        call round_trip(error, text, 3, 'text', csize=s3); if (allocated(error)) return
        call round_trip(error, text, 19, 'text', csize=s19); if (allocated(error)) return
        call check(error, s1 < size(text) / 2, 'level 1 halves text'); if (allocated(error)) return
        call check(error, s3 <= s1 .and. s19 < s3, 'higher levels are smaller'); if (allocated(error)) return
        call round_trip(error, random_bytes(100000, 4), 19, 'random', csize=sr); if (allocated(error)) return
        call check(error, sr <= 100000 + 20, 'random data stored in raw blocks')
    end subroutine test_compresses

    !> A source shorter or longer than its declared size is an error.
    subroutine test_size_mismatch(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(memory_source) :: src
        type(memory_sink) :: snk
        type(zip_error) :: err
        src%data = text_bytes(1000, 1)
        call zstd_compress(src, snk, 3, err, content_size=1001_int64)
        call check(error, err%code, ZIP_ERR_ARGUMENT, 'shorter than declared'); if (allocated(error)) return
        src%data = text_bytes(1000, 1)
        call zstd_compress(src, snk, 3, err, content_size=999_int64)
        call check(error, err%code, ZIP_ERR_ARGUMENT, 'longer than declared')
    end subroutine test_size_mismatch

    !> Levels outside 1..19 are rejected.
    subroutine test_bad_level(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(memory_source) :: src
        type(memory_sink) :: snk
        type(zip_error) :: err
        src%data = text_bytes(100, 1)
        call zstd_compress(src, snk, 0, err)
        call check(error, err%code, ZIP_ERR_ARGUMENT, 'level 0'); if (allocated(error)) return
        call zstd_compress(src, snk, 20, err)
        call check(error, err%code, ZIP_ERR_ARGUMENT, 'level 20')
    end subroutine test_bad_level

end module test_zstd
