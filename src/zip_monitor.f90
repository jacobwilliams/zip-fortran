!> Progress reports and cancellation for long archive operations.
!>
!> Extend `zip_progress` with an `update` procedure, and give an object of
!> the new type to `zip_archive%set_progress`. Extracting, testing, adding
!> and committing then report how far they are, and stop with
!> `ZIP_ERR_CANCELLED` when `update` sets `cancel`:
!>
!>```fortran
!> type, extends(zip_progress) :: printer
!> contains
!>     procedure :: update => print_percent
!> end type printer
!> ...
!> subroutine print_percent(self, name, done, total, cancel)
!>     class(printer), intent(inout) :: self
!>     character(len=*), intent(in) :: name
!>     integer(int64), intent(in) :: done, total
!>     logical, intent(inout) :: cancel
!>     if (total > 0) print '(a,1x,i0,a)', name, 100 * done / total, '%'
!> end subroutine print_percent
!>```
module zip_monitor
    use zip_kinds, only: int64
    implicit none
    private

    !> Receives progress reports, and can cancel the operation. The
    !> extending type's components hold what `update` needs.
    type, abstract, public :: zip_progress
    contains
        procedure(progress_update), deferred :: update
    end type zip_progress

    abstract interface
        !> Called when an entry starts and after each piece of data (about
        !> every 64 KiB), on the thread that runs the operation.
        !>
        !> `done` and `total` count uncompressed bytes when extracting,
        !> testing and adding, and compressed bytes copied when `commit` or
        !> `close` rewrites an archive. `done` never decreases, and the last
        !> report of a successful operation has `done == total`.
        subroutine progress_update(self, name, done, total, cancel)
            import :: zip_progress, int64
            class(zip_progress), intent(inout) :: self  !! the progress object
            character(len=*), intent(in) :: name  !! entry being processed ('' when there is none)
            integer(int64), intent(in) :: done  !! bytes processed so far in this operation
            integer(int64), intent(in) :: total  !! bytes the operation processes in all
            logical, intent(inout) :: cancel  !! .false. on entry; set it to .true. to stop the operation
        end subroutine progress_update
    end interface

end module zip_monitor
