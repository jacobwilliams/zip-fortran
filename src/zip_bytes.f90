!> Little-endian field access and positioned file I/O.
!>
!> Fields are decoded with explicit shifts and masks (not TRANSFER), so the
!> code is independent of the host byte order. Unsigned 32-bit values are
!> returned in int64 so they are never negative.
!>
!> Byte positions in arrays are 1-based (Fortran); file offsets are 0-based
!> (as in the ZIP format) and converted to 1-based stream positions here.
module zip_bytes
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_ERR_IO, ZIP_ERR_FORMAT
    implicit none
    private

    public :: get_u8, get_u16, get_u32, get_u64
    public :: put_u16, put_u32, put_u64
    public :: u8_of
    public :: to_int8
    public :: bytes_to_string, string_to_bytes
    public :: read_at

    integer(int64), parameter :: mask8 = int(z'FF', int64)

contains

    !> Unsigned value (0..255) of a byte.
    elemental integer(int32) function u8_of(b)
        integer(int8), intent(in) :: b
        u8_of = iand(int(b, int32), 255_int32)
    end function u8_of

    !> The int8 with the same bit pattern as `v` (0..255).
    elemental integer(int8) function to_int8(v)
        integer(int32), intent(in) :: v
        integer(int32) :: w
        w = iand(v, 255_int32)
        if (w > 127) w = w - 256
        to_int8 = int(w, int8)
    end function to_int8

    pure integer(int32) function get_u8(b, p)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: p
        get_u8 = u8_of(b(p))
    end function get_u8

    pure integer(int32) function get_u16(b, p)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: p
        get_u16 = ior(u8_of(b(p)), shiftl(u8_of(b(p+1)), 8))
    end function get_u16

    pure integer(int64) function get_u32(b, p)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: p
        get_u32 = ior(ior(int(u8_of(b(p)), int64), shiftl(int(u8_of(b(p+1)), int64), 8)), &
                      ior(shiftl(int(u8_of(b(p+2)), int64), 16), shiftl(int(u8_of(b(p+3)), int64), 24)))
    end function get_u32

    !> Unsigned 64-bit value. Returns -1 if it does not fit in int64
    !> (top bit set): callers must treat negative results as invalid.
    pure integer(int64) function get_u64(b, p)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: p
        if (b(p+7) < 0) then
            get_u64 = -1
        else
            get_u64 = ior(get_u32(b, p), shiftl(get_u32(b, p+4), 32))
        end if
    end function get_u64

    pure subroutine put_u16(b, p, v)
        integer(int8), intent(inout) :: b(:)
        integer, intent(in) :: p
        integer(int32), intent(in) :: v
        b(p)   = to_int8(v)
        b(p+1) = to_int8(shiftr(v, 8))
    end subroutine put_u16

    pure subroutine put_u32(b, p, v)
        integer(int8), intent(inout) :: b(:)
        integer, intent(in) :: p
        integer(int64), intent(in) :: v
        integer :: k
        do k = 0, 3
            b(p+k) = to_int8(int(iand(shiftr(v, 8*k), mask8), int32))
        end do
    end subroutine put_u32

    pure subroutine put_u64(b, p, v)
        integer(int8), intent(inout) :: b(:)
        integer, intent(in) :: p
        integer(int64), intent(in) :: v
        integer :: k
        do k = 0, 7
            b(p+k) = to_int8(int(iand(shiftr(v, 8*k), mask8), int32))
        end do
    end subroutine put_u64

    pure function bytes_to_string(b) result(s)
        integer(int8), intent(in) :: b(:)
        character(len=:), allocatable :: s
        integer :: i
        allocate(character(len=size(b)) :: s)
        do i = 1, size(b)
            s(i:i) = achar(u8_of(b(i)))
        end do
    end function bytes_to_string

    pure function string_to_bytes(s) result(b)
        character(len=*), intent(in) :: s
        integer(int8), allocatable :: b(:)
        integer :: i
        allocate(b(len(s)))
        do i = 1, len(s)
            b(i) = to_int8(iachar(s(i:i)))
        end do
    end function string_to_bytes

    !> Read exactly size(buf) bytes starting at 0-based file `offset`.
    !> `file_size` bounds the read: a request past the end is a format error
    !> (it means an offset or length in the archive is wrong), not an I/O error.
    subroutine read_at(unit, file_size, offset, buf, err)
        integer, intent(in) :: unit
        integer(int64), intent(in) :: file_size, offset
        integer(int8), intent(out) :: buf(:)
        type(zip_error), intent(inout) :: err
        integer :: ios
        character(len=256) :: iomsg
        if (offset < 0 .or. offset > file_size - size(buf, kind=int64)) then
            call err%set(ZIP_ERR_FORMAT, 'record extends past the end of the file')
            return
        end if
        if (size(buf) == 0) return
        read(unit, pos=offset + 1, iostat=ios, iomsg=iomsg) buf
        if (ios /= 0) call err%set(ZIP_ERR_IO, 'read failed: '//trim(iomsg))
    end subroutine read_at

end module zip_bytes
