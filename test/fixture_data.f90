!> Contents of the committed fixture archives.
!> Must stay in sync with test/fixtures/make_fixtures.py.
module fixture_data
    use zip_kinds, only: int8, int32
    use zip_bytes, only: to_int8
    implicit none
    private

    public :: fixture, scratch
    public :: hello_text, binary_data, big_data, utf8_name, utf8_text

    character(len=*), parameter :: fixture_dir = 'test/fixtures/'
    character(len=*), parameter :: scratch_dir = 'test/tmp/'

contains

    !> Path of a committed fixture, e.g. fixture('stored.zip').
    pure function fixture(name) result(path)
        character(len=*), intent(in) :: name  !! file name inside test/fixtures/, e.g. 'stored.zip'
        character(len=:), allocatable :: path
        path = fixture_dir//name
    end function fixture

    !> Path in the (gitignored) scratch directory.
    pure function scratch(name) result(path)
        character(len=*), intent(in) :: name  !! file name inside test/tmp/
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
        s = 'h'//achar(195)//achar(169)//'llo_w'//achar(195)//achar(182)//'rld_' &
            //achar(230)//achar(151)//achar(165)//achar(230)//achar(156)//achar(172)//'.txt'
    end function utf8_name

    !> Contents of the entry in utf8.zip.
    pure function utf8_text() result(s)
        character(len=:), allocatable :: s
        s = 'unicode'//achar(10)
    end function utf8_text

end module fixture_data
