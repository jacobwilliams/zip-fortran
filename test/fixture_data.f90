!> Contents of the committed fixture archives.
!> Must stay in sync with test/fixtures/make_fixtures.py.
module fixture_data
    use zip_kinds, only: int8, int32
    use zip_bytes, only: to_int8
    implicit none
    private

    public :: fixture, scratch
    public :: hello_text, binary_data, big_data, utf8_name, utf8_text
    public :: read_file_bytes, write_file_bytes

    character(len=*), parameter :: fixture_dir = 'test/fixtures/'
    character(len=*), parameter :: scratch_dir = 'build/tmp/'

contains

    !> Path of a committed fixture, e.g. fixture('stored.zip').
    pure function fixture(name) result(path)
        character(len=*), intent(in) :: name  !! file name inside test/fixtures/, e.g. 'stored.zip'
        character(len=:), allocatable :: path
        path = fixture_dir//name
    end function fixture

    !> Path in the (gitignored) scratch directory.
    pure function scratch(name) result(path)
        character(len=*), intent(in) :: name  !! file name inside build/tmp/
        character(len=:), allocatable :: path
        path = scratch_dir//name
    end function scratch

    !> Contents of hello.txt.
    pure function hello_text() result(s)
        character(len=:), allocatable :: s
        s = 'Hello, World!'//achar(10)
    end function hello_text

    !> bytes(range(256)) * 4
    pure function binary_data() result(b)
        integer(int8), allocatable :: b(:)
        integer(int32) :: i
        allocate(b(1024))
        do i = 0, 1023
            b(i + 1) = to_int8(mod(i, 256_int32))
        end do
    end function binary_data

    !> bytes(((i * 7 + 3) % 251) for i in range(100_000))
    pure function big_data() result(b)
        integer(int8), allocatable :: b(:)
        integer(int32) :: i
        allocate(b(100000))
        do i = 0, 99999
            b(i + 1) = to_int8(mod(i * 7 + 3, 251_int32))
        end do
    end function big_data

    !> "héllo_wörld_日本.txt" encoded as UTF-8.
    pure function utf8_name() result(s)
        character(len=:), allocatable :: s
        s = 'h'//char(195)//char(169)//'llo_w'//char(195)//char(182)//'rld_' &
            //char(230)//char(151)//char(165)//char(230)//char(156)//char(172)//'.txt'
    end function utf8_name

    !> Contents of the entry in utf8.zip.
    pure function utf8_text() result(s)
        character(len=:), allocatable :: s
        s = 'unicode'//achar(10)
    end function utf8_text

    !> Whole contents of a file, as bytes (empty if it does not exist).
    function read_file_bytes(path) result(b)
        character(len=*), intent(in) :: path  !! file to read
        integer(int8), allocatable :: b(:)
        integer :: u, n, ios
        open(newunit=u, file=path, status='old', access='stream', form='unformatted', action='read', iostat=ios)
        if (ios /= 0) then
            allocate(b(0))
            return
        end if
        inquire(unit=u, size=n)
        allocate(b(n))
        if (n > 0) read(u) b
        close(u)
    end function read_file_bytes

    !> Write `b` to the file at `path`, replacing it.
    subroutine write_file_bytes(path, b)
        character(len=*), intent(in) :: path  !! file to write
        integer(int8), intent(in) :: b(:)  !! contents
        integer :: u
        open(newunit=u, file=path, status='replace', access='stream', form='unformatted', action='write')
        write(u) b
        close(u)
    end subroutine write_file_bytes

end module fixture_data
