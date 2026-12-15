!> Compression and decompression of whole arrays in memory.
!>
!> These take the input as an array and return the output as a new
!> allocatable array, for data that is already in memory (such as a chunk
!> of a larger array). They cost fewer copies than wrapping the arrays in a
!> `memory_source` and `memory_sink` yourself:
!>
!>  * the input is read in place (through an `array_source`), not copied
!>    into a source first;
!>  * the output is allocated at its final size when that is known (from
!>    `expected`, or a Zstandard frame's content size) and then moved, not
!>    copied, into `output`.
!>
!> The coders still copy the input into their own buffers, and the
!> decoders copy their output out of their window, as for any source and
!> sink.
module zip_codecs
    use zip_kinds, only: int8, int64
    use zip_errors, only: zip_error
    use zip_stream, only: array_source, memory_sink
    use zip_zstd_tables, only: zstd_magic, zstd_block_max
    use zip_zstd_encode, only: zstd_compress
    use zip_zstd_decode, only: zstd_decompress
    use zip_deflate, only: deflate
    use zip_inflate, only: inflate
    implicit none
    private

    public :: zstd_compress_bytes, zstd_decompress_bytes
    public :: deflate_bytes, inflate_bytes

    !> Most bytes one byte of a valid Zstandard frame can stand for: an RLE
    !> block of 3 header bytes and 1 data byte gives up to 128 KiB.
    integer(int64), parameter :: zstd_max_ratio = zstd_block_max / 4

contains

    !> Compress `input` into one Zstandard frame, which records the content
    !> size (so that `zstd_decompress_bytes` can allocate its output once).
    subroutine zstd_compress_bytes(input, output, level, err, checksum)
        integer(int8), intent(in), target, contiguous :: input(:)  !! the data
        integer(int8), allocatable, intent(out) :: output(:)  !! the frame (empty on failure)
        integer, intent(in) :: level  !! 1 (fastest) .. 19 (smallest)
        type(zip_error), intent(inout) :: err  !! set on failure
        logical, intent(in), optional :: checksum  !! add the XXH64 content checksum (default .false.)
        type(array_source) :: src
        type(memory_sink) :: snk
        integer(int64) :: n
        n = size(input, kind=int64)
        src%data => input
        ! zstd's bound: incompressible data costs 3 bytes a block, plus the header.
        call snk%reserve(n + n / 256 + 64 + 3 * (n / zstd_block_max), err)
        if (err%ok()) call zstd_compress(src, snk, level, err, content_size=n, checksum=checksum)
        call finish(snk, output, err)
    end subroutine zstd_compress_bytes

    !> Decompress all the Zstandard frames in `input`.
    !>
    !> The output is allocated once at its final size when that is known:
    !> from `expected` if given, otherwise from the content size in the
    !> first frame's header. Otherwise it grows as it is written. Getting a
    !> size other than `expected` is not an error; compare `size(output)`.
    subroutine zstd_decompress_bytes(input, output, err, expected)
        integer(int8), intent(in), target, contiguous :: input(:)  !! one or more frames
        integer(int8), allocatable, intent(out) :: output(:)  !! the data (empty on failure)
        type(zip_error), intent(inout) :: err  !! set on failure
        integer(int64), intent(in), optional :: expected  !! size of the output, if known
        type(array_source) :: src
        type(memory_sink) :: snk
        integer(int64) :: n
        src%data => input
        if (present(expected)) then
            n = expected
        else
            ! A header could claim any size; no valid frame expands more than this.
            n = min(frame_content_size(input), zstd_max_ratio * size(input, kind=int64))
        end if
        call snk%reserve(n, err)
        if (err%ok()) call zstd_decompress(src, snk, err)
        call finish(snk, output, err)
    end subroutine zstd_decompress_bytes

    !> Compress `input` into a raw DEFLATE stream.
    subroutine deflate_bytes(input, output, level, err)
        integer(int8), intent(in), target, contiguous :: input(:)  !! the data
        integer(int8), allocatable, intent(out) :: output(:)  !! the stream (empty on failure)
        integer, intent(in) :: level  !! 0 (store only) .. 9 (best compression)
        type(zip_error), intent(inout) :: err  !! set on failure
        type(array_source) :: src
        type(memory_sink) :: snk
        integer(int64) :: n
        n = size(input, kind=int64)
        src%data => input
        ! Stored blocks cost 5 bytes per 65535 (deflate's bound, generously).
        call snk%reserve(n + n / 1024 + 64, err)
        if (err%ok()) call deflate(src, snk, level, err)
        call finish(snk, output, err)
    end subroutine deflate_bytes

    !> Decompress a raw DEFLATE stream. The output is allocated once when
    !> `expected` is given, and grows as it is written otherwise. Getting a
    !> size other than `expected` is not an error; compare `size(output)`.
    subroutine inflate_bytes(input, output, err, expected)
        integer(int8), intent(in), target, contiguous :: input(:)  !! the stream
        integer(int8), allocatable, intent(out) :: output(:)  !! the data (empty on failure)
        type(zip_error), intent(inout) :: err  !! set on failure
        integer(int64), intent(in), optional :: expected  !! size of the output, if known
        type(array_source) :: src
        type(memory_sink) :: snk
        src%data => input
        if (present(expected)) call snk%reserve(expected, err)
        if (err%ok()) call inflate(src, snk, err)
        call finish(snk, output, err)
    end subroutine inflate_bytes

    !> Move the sink's bytes into `output`, or make it empty on failure.
    subroutine finish(snk, output, err)
        type(memory_sink), intent(inout) :: snk  !! the coder's output
        integer(int8), allocatable, intent(out) :: output(:)  !! receives it
        type(zip_error), intent(in) :: err  !! the coder's status
        if (err%ok()) then
            call snk%take(output)
        else
            allocate(output(0))
        end if
    end subroutine finish

    !> Content size from the header of the Zstandard frame that `b` starts
    !> with, or 0 if `b` does not start with one or it has no content size.
    pure integer(int64) function frame_content_size(b) result(fcs)
        integer(int8), intent(in) :: b(:)  !! the input
        integer, parameter :: did_bytes(0:3) = [0, 1, 2, 4], fcs_bytes(0:3) = [0, 2, 4, 8]
        integer :: fhd, p, k, i
        fcs = 0
        if (size(b) < 5) return
        if (le(1, 4) /= zstd_magic) return
        fhd = iand(int(b(5)), 255)
        p = 6
        if (.not. btest(fhd, 5)) p = p + 1                ! window descriptor
        p = p + did_bytes(iand(fhd, 3))                    ! dictionary id
        k = fcs_bytes(shiftr(fhd, 6))
        if (k == 0 .and. btest(fhd, 5)) k = 1              ! single segment: 1 byte
        if (k == 0 .or. p + k - 1 > size(b)) return
        fcs = 0
        do i = k - 1, 0, -1
            fcs = ior(shiftl(fcs, 8), int(iand(int(b(p + i)), 255), int64))
        end do
        if (k == 2) fcs = fcs + 256
        if (fcs < 0) fcs = 0                               ! 8 bytes past huge(fcs)
    contains
        !> Little-endian value of the n <= 4 bytes at b(i).
        pure integer(int64) function le(i, n)
            integer, intent(in) :: i  !! index of the first byte
            integer, intent(in) :: n  !! number of bytes
            integer :: j
            le = 0
            do j = n - 1, 0, -1
                le = ior(shiftl(le, 8), int(iand(int(b(i + j)), 255), int64))
            end do
        end function le
    end function frame_content_size

end module zip_codecs
