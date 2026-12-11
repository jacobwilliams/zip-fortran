!> DEFLATE decoder on raw streams. Every vector was checked against zlib.
module test_inflate
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_OK, ZIP_ERR_FORMAT
    use zip_bytes, only: to_int8, bytes_to_string
    use zip_stream, only: memory_source, memory_sink
    use zip_inflate, only: inflate
    implicit none
    private

    public :: collect_inflate_tests

    !> zlib level 9 raw deflate of 'hello hello hello\n' (a fixed-Huffman block).
    integer(int32), parameter :: fixed_hello(11) = [int(z'cb'), int(z'48'), int(z'cd'), int(z'c9'), int(z'c9'), &
        int(z'57'), int(z'c8'), int(z'40'), int(z'90'), int(z'5c'), int(z'00')]

contains

    !> Collect the DEFLATE decoder tests.
    subroutine collect_inflate_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('stored-block', test_stored_block), &
            new_unittest('fixed-huffman', test_fixed), &
            new_unittest('empty-stream', test_empty), &
            new_unittest('multiple-blocks', test_two_blocks), &
            new_unittest('invalid-block-type', test_bad_btype), &
            new_unittest('stored-length-check', test_bad_nlen), &
            new_unittest('distance-too-far', test_distance_too_far), &
            new_unittest('oversubscribed-code', test_oversubscribed), &
            new_unittest('truncated-every-length', test_truncated), &
            new_unittest('empty-input', test_no_input) ]
    end subroutine collect_inflate_tests

    !> Inflate `stream` from memory; return the output and the error.
    subroutine run(stream, out, err)
        integer(int32), intent(in) :: stream(:)  !! compressed bytes, as values 0..255
        character(len=:), allocatable, intent(out) :: out  !! decompressed data
        type(zip_error), intent(out) :: err  !! error from inflate
        type(memory_source) :: src
        type(memory_sink) :: snk
        src%data = to_int8(stream)
        call inflate(src, snk, err)
        out = bytes_to_string(snk%bytes())
    end subroutine run

    !> A stored block holds its bytes uncompressed.
    subroutine test_stored_block(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([1, 5, 0, int(z'FA'), int(z'FF'), iachar('h'), iachar('e'), iachar('l'), iachar('l'), iachar('o')], &
                 out, err)
        call check(error, err%code, ZIP_OK, 'status'); if (allocated(error)) return
        call check(error, out, 'hello', 'output')
    end subroutine test_stored_block

    !> A fixed-Huffman block with literals and back-references.
    subroutine test_fixed(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run(fixed_hello, out, err)
        call check(error, err%code, ZIP_OK, 'status'); if (allocated(error)) return
        call check(error, out, 'hello hello hello'//achar(10), 'output')
    end subroutine test_fixed

    !> The empty stream (one fixed block with only end-of-block).
    subroutine test_empty(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([3, 0], out, err)
        call check(error, err%code == ZIP_OK .and. len(out) == 0, 'empty output')
    end subroutine test_empty

    !> A non-final stored block followed by a final fixed block.
    subroutine test_two_blocks(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([0, 3, 0, int(z'FC'), int(z'FF'), iachar('a'), iachar('b'), iachar('c'), fixed_hello], out, err)
        call check(error, err%code, ZIP_OK, 'status'); if (allocated(error)) return
        call check(error, out, 'abchello hello hello'//achar(10), 'output')
    end subroutine test_two_blocks

    !> Block type 3 is reserved.
    subroutine test_bad_btype(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([7], out, err)
        call check(error, err%code, ZIP_ERR_FORMAT, 'status'); if (allocated(error)) return
        call check(error, index(err%message, 'block type') > 0, 'message: '//err%message)
    end subroutine test_bad_btype

    !> LEN and NLEN of a stored block must be complements.
    subroutine test_bad_nlen(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([1, 5, 0, 0, 0, iachar('h'), iachar('e'), iachar('l'), iachar('l'), iachar('o')], out, err)
        call check(error, err%code, ZIP_ERR_FORMAT, 'status')
    end subroutine test_bad_nlen

    !> A back-reference before the start of the output.
    subroutine test_distance_too_far(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([3, 2, 0], out, err)
        call check(error, err%code, ZIP_ERR_FORMAT, 'status'); if (allocated(error)) return
        call check(error, index(err%message, 'distance') > 0, 'message: '//err%message)
    end subroutine test_distance_too_far

    !> Four 1-bit codes cannot exist: the code-length code is over-subscribed.
    subroutine test_oversubscribed(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        call run([5, 0, int(z'92'), 4], out, err)
        call check(error, err%code, ZIP_ERR_FORMAT, 'status'); if (allocated(error)) return
        call check(error, index(err%message, 'code-length') > 0, 'message: '//err%message)
    end subroutine test_oversubscribed

    !> Every proper prefix of a valid stream is reported as truncated.
    subroutine test_truncated(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        integer :: n
        do n = 0, size(fixed_hello) - 1
            call run(fixed_hello(1:n), out, err)
            call check(error, err%code, ZIP_ERR_FORMAT, 'prefix not rejected')
            if (allocated(error)) return
        end do
    end subroutine test_truncated

    !> No input at all is an error, not an empty result.
    subroutine test_no_input(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=:), allocatable :: out
        type(zip_error) :: err
        integer(int32) :: none(0)
        call run(none, out, err)
        call check(error, err%code, ZIP_ERR_FORMAT, 'status')
    end subroutine test_no_input

end module test_inflate
