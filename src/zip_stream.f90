!> Byte sources and sinks.
!>
!> Decoders read compressed data from a `byte_source` and write their output
!> to a `byte_sink`, so they work the same whether the data lives in a file or
!> in memory, and need no knowledge of archives.
module zip_stream
    use zip_kinds, only: int8, int64
    use zip_errors, only: zip_error, ZIP_ERR_LIMIT
    use zip_bytes, only: read_at
    implicit none
    private

    !> Something bytes can be read from, in order.
    type, abstract, public :: byte_source
    contains
        procedure(source_read), deferred :: read
    end type byte_source

    !> Something bytes can be written to, in order.
    type, abstract, public :: byte_sink
    contains
        procedure(sink_put), deferred :: put
    end type byte_sink

    abstract interface
        !> Read up to size(buf) bytes. `n` is the number read; 0 means the
        !> source is exhausted.
        subroutine source_read(self, buf, n, err)
            import :: byte_source, int8, zip_error
            class(byte_source), intent(inout) :: self  !! the source
            integer(int8), intent(out) :: buf(:)  !! receives the bytes
            integer, intent(out) :: n  !! number of bytes read into buf(1:n)
            type(zip_error), intent(inout) :: err  !! set on failure
        end subroutine source_read

        !> Write all of `data`.
        subroutine sink_put(self, data, err)
            import :: byte_sink, int8, zip_error
            class(byte_sink), intent(inout) :: self  !! the sink
            integer(int8), intent(in) :: data(:)  !! bytes to write
            type(zip_error), intent(inout) :: err  !! set on failure
        end subroutine sink_put
    end interface

    !> A region of an open file: `remaining` bytes starting at `offset`.
    type, extends(byte_source), public :: file_source
        integer :: unit = 0                 !! unit open for unformatted stream reading
        integer(int64) :: file_size = 0     !! size of the file
        integer(int64) :: offset = 0        !! 0-based offset of the next byte
        integer(int64) :: remaining = 0     !! bytes left in the region
    contains
        procedure :: read => file_source_read
    end type file_source

    !> An array in memory.
    type, extends(byte_source), public :: memory_source
        integer(int8), allocatable :: data(:)   !! the bytes
        integer(int64) :: pos = 0               !! number of bytes already read
    contains
        procedure :: read => memory_source_read
    end type memory_source

    !> The caller's array, read in place (not copied). It must stay in place,
    !> unchanged, while the source is used: point `data` at a `target` that
    !> outlives it.
    type, extends(byte_source), public :: array_source
        integer(int8), pointer, contiguous :: data(:) => null()  !! the bytes
        integer(int64) :: pos = 0               !! number of bytes already read
    contains
        procedure :: read => array_source_read
    end type array_source

    !> A growable array in memory.
    type, extends(byte_sink), public :: memory_sink
        integer(int8), allocatable :: data(:)   !! storage; only data(1:n) is valid
        integer(int64) :: n = 0                 !! number of bytes written
        !> Expected total, if known: the storage grows no further than this
        !> unless more data comes (so that it can end exactly full).
        integer(int64) :: expected = -1
    contains
        procedure :: put => memory_sink_put
        procedure :: bytes => memory_sink_bytes
        procedure :: reserve => memory_sink_reserve
        procedure :: take => memory_sink_take
    end type memory_sink

contains

    !> Read the next bytes of the file region.
    subroutine file_source_read(self, buf, n, err)
        class(file_source), intent(inout) :: self  !! the source
        integer(int8), intent(out) :: buf(:)  !! receives the bytes
        integer, intent(out) :: n  !! number of bytes read into buf(1:n)
        type(zip_error), intent(inout) :: err  !! set on failure
        n = int(min(int(size(buf), int64), self%remaining))
        if (n <= 0) then
            n = 0
            return
        end if
        call read_at(self%unit, self%file_size, self%offset, buf(1:n), err)
        if (.not. err%ok()) then
            n = 0
            return
        end if
        self%offset = self%offset + n
        self%remaining = self%remaining - n
    end subroutine file_source_read

    !> Read the next bytes of the array.
    subroutine memory_source_read(self, buf, n, err)
        class(memory_source), intent(inout) :: self  !! the source
        integer(int8), intent(out) :: buf(:)  !! receives the bytes
        integer, intent(out) :: n  !! number of bytes read into buf(1:n)
        type(zip_error), intent(inout) :: err  !! unused: reading memory cannot fail
        if (.not. err%ok()) continue
        n = 0
        if (.not. allocated(self%data)) return
        n = int(min(int(size(buf), int64), size(self%data, kind=int64) - self%pos))
        if (n <= 0) then
            n = 0
            return
        end if
        buf(1:n) = self%data(self%pos + 1 : self%pos + n)
        self%pos = self%pos + n
    end subroutine memory_source_read

    !> Read the next bytes of the caller's array.
    subroutine array_source_read(self, buf, n, err)
        class(array_source), intent(inout) :: self  !! the source
        integer(int8), intent(out) :: buf(:)  !! receives the bytes
        integer, intent(out) :: n  !! number of bytes read into buf(1:n)
        type(zip_error), intent(inout) :: err  !! unused: reading memory cannot fail
        if (.not. err%ok()) continue
        n = 0
        if (.not. associated(self%data)) return
        n = int(min(int(size(buf), int64), size(self%data, kind=int64) - self%pos))
        if (n <= 0) then
            n = 0
            return
        end if
        buf(1:n) = self%data(self%pos + 1 : self%pos + n)
        self%pos = self%pos + n
    end subroutine array_source_read

    !> Before anything is written, allocate room for `n` bytes and expect
    !> exactly that many, so that the storage ends exactly full (and `take`
    !> need not copy) when they come. More bytes are still accepted.
    subroutine memory_sink_reserve(self, n, err)
        class(memory_sink), intent(inout) :: self  !! the sink, still empty
        integer(int64), intent(in) :: n  !! number of bytes expected
        type(zip_error), intent(inout) :: err  !! set if memory cannot be allocated
        integer :: ios
        if (self%n /= 0 .or. n <= 0) return
        if (allocated(self%data)) deallocate(self%data)
        allocate(self%data(n), stat=ios)
        if (ios /= 0) then
            call err%set(ZIP_ERR_LIMIT, 'out of memory')
            return
        end if
        self%expected = n
    end subroutine memory_sink_reserve

    !> Move the bytes written so far into `b`, leaving the sink empty. The
    !> storage itself is moved, not copied, when it is exactly full.
    subroutine memory_sink_take(self, b)
        class(memory_sink), intent(inout) :: self  !! the sink
        integer(int8), allocatable, intent(out) :: b(:)  !! receives the bytes
        if (.not. allocated(self%data)) then
            allocate(b(0))
        else if (self%n == size(self%data, kind=int64)) then
            call move_alloc(self%data, b)
        else
            b = self%data(1:self%n)
            deallocate(self%data)
        end if
        self%n = 0
        self%expected = -1
    end subroutine memory_sink_take

    !> Append bytes, growing the storage geometrically (but not past the
    !> expected total, if set and enough).
    subroutine memory_sink_put(self, data, err)
        class(memory_sink), intent(inout) :: self  !! the sink
        integer(int8), intent(in) :: data(:)  !! bytes to append
        type(zip_error), intent(inout) :: err  !! set if memory cannot be allocated
        integer(int8), allocatable :: tmp(:)
        integer(int64) :: need, cap
        integer :: ios
        need = self%n + size(data)
        if (.not. allocated(self%data)) then
            allocate(self%data(max(need, 4096_int64)), stat=ios)
            if (ios /= 0) then
                call err%set(ZIP_ERR_LIMIT, 'out of memory')
                return
            end if
        end if
        if (need > size(self%data, kind=int64)) then
            cap = max(need, 2 * size(self%data, kind=int64))
            if (self%expected >= need) cap = min(cap, self%expected)
            allocate(tmp(cap), stat=ios)
            if (ios /= 0) then
                call err%set(ZIP_ERR_LIMIT, 'out of memory')
                return
            end if
            tmp(1:self%n) = self%data(1:self%n)
            call move_alloc(tmp, self%data)
        end if
        self%data(self%n + 1 : need) = data
        self%n = need
    end subroutine memory_sink_put

    !> Copy of the bytes written so far.
    function memory_sink_bytes(self) result(b)
        class(memory_sink), intent(in) :: self  !! the sink
        integer(int8), allocatable :: b(:)
        if (allocated(self%data)) then
            b = self%data(1:self%n)
        else
            allocate(b(0))
        end if
    end function memory_sink_bytes

end module zip_stream
