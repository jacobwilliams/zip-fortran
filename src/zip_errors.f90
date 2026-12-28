!> Error codes and the `zip_error` type.
!>
!> The library never stops the program. Internally every fallible routine
!> takes a `type(zip_error)` argument; public routines turn it into the
!> optional `stat` / `errmsg` arguments with `zip_error_report`.
module zip_errors
    implicit none
    private

    integer, parameter, public :: ZIP_OK              = 0
    integer, parameter, public :: ZIP_ERR_IO          = 1  !! a file could not be opened, read or written
    integer, parameter, public :: ZIP_ERR_NOT_ZIP     = 2  !! no end-of-central-directory record found
    integer, parameter, public :: ZIP_ERR_FORMAT      = 3  !! malformed or inconsistent archive structure
    integer, parameter, public :: ZIP_ERR_UNSUPPORTED = 4  !! valid ZIP using a feature this library lacks
    integer, parameter, public :: ZIP_ERR_CRC         = 5  !! data does not match its checksum (CRC-32, or a zstd frame's XXH64)
    integer, parameter, public :: ZIP_ERR_NOT_FOUND   = 6  !! no entry with that name or index
    integer, parameter, public :: ZIP_ERR_ARGUMENT    = 7  !! invalid argument, or archive in the wrong state
    integer, parameter, public :: ZIP_ERR_LIMIT       = 8  !! a safety limit was exceeded
    integer, parameter, public :: ZIP_ERR_UNSAFE_PATH = 9  !! entry name would write outside the target directory
    integer, parameter, public :: ZIP_ERR_CANCELLED   = 10 !! the progress object (`set_progress`) cancelled the operation

    type, public :: zip_error
        integer :: code = ZIP_OK
        character(len=:), allocatable :: message
    contains
        procedure :: ok => zip_error_ok
        procedure :: set => zip_error_set
        procedure :: clear => zip_error_clear
    end type zip_error

    public :: zip_error_name
    public :: zip_error_report

contains

    !> True if no error is recorded.
    elemental logical function zip_error_ok(self)
        class(zip_error), intent(in) :: self  !! the error to inspect
        zip_error_ok = self%code == ZIP_OK
    end function zip_error_ok

    !> Record an error, replacing any previous one.
    pure subroutine zip_error_set(self, code, message)
        class(zip_error), intent(inout) :: self  !! the error to set
        integer, intent(in) :: code  !! one of the ZIP_ERR_* codes
        character(len=*), intent(in) :: message  !! details, e.g. the entry or file involved
        self%code = code
        self%message = message
    end subroutine zip_error_set

    !> Reset to "no error".
    pure subroutine zip_error_clear(self)
        class(zip_error), intent(inout) :: self  !! the error to clear
        self%code = ZIP_OK
        if (allocated(self%message)) deallocate(self%message)
    end subroutine zip_error_clear

    !> Short name of an error code, e.g. for log messages.
    pure function zip_error_name(code) result(name)
        integer, intent(in) :: code  !! a ZIP_OK or ZIP_ERR_* code
        character(len=:), allocatable :: name
        select case (code)
        case (ZIP_OK);              name = 'ok'
        case (ZIP_ERR_IO);          name = 'I/O error'
        case (ZIP_ERR_NOT_ZIP);     name = 'not a ZIP archive'
        case (ZIP_ERR_FORMAT);      name = 'malformed archive'
        case (ZIP_ERR_UNSUPPORTED); name = 'unsupported feature'
        case (ZIP_ERR_CRC);         name = 'CRC mismatch'
        case (ZIP_ERR_NOT_FOUND);   name = 'entry not found'
        case (ZIP_ERR_ARGUMENT);    name = 'invalid argument'
        case (ZIP_ERR_LIMIT);       name = 'safety limit exceeded'
        case (ZIP_ERR_UNSAFE_PATH); name = 'unsafe entry name'
        case (ZIP_ERR_CANCELLED);   name = 'cancelled'
        case default;               name = 'unknown error'
        end select
    end function zip_error_name

    !> Copy an error into a public routine's optional `stat`/`errmsg` arguments.
    !> `errmsg` is only allocated when there is an error.
    pure subroutine zip_error_report(err, stat, errmsg)
        type(zip_error), intent(in) :: err  !! the error to report (may be ZIP_OK)
        integer, intent(out), optional :: stat  !! receives `err%code`
        character(len=:), allocatable, intent(out), optional :: errmsg  !! receives a description, if there is an error
        if (present(stat)) stat = err%code
        if (present(errmsg) .and. err%code /= ZIP_OK) then
            if (allocated(err%message)) then
                errmsg = zip_error_name(err%code)//': '//err%message
            else
                errmsg = zip_error_name(err%code)
            end if
        end if
    end subroutine zip_error_report

end module zip_errors
