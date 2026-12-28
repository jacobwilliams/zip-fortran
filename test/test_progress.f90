!> Progress reports and cancellation (`set_progress`): what is reported for
!> each operation, and that cancelling leaves things as any failure does.
module test_progress
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_kinds, only: int8, int64
    use zip_fortran
    use zip_os, only: zip_file_exists, zip_delete_file
    use fixture_data, only: scratch, read_file_bytes, write_file_bytes
    implicit none
    private

    public :: collect_progress_tests

    !> Records every report, and cancels once `done` reaches `cancel_at`.
    type, extends(zip_progress) :: recorder
        integer :: calls = 0
        integer(int64) :: first_done = -1, last_done = -1, total = -1
        logical :: backwards = .false.        !! `done` decreased
        logical :: total_changed = .false.    !! `total` differed between reports
        logical :: over = .false.             !! `done` exceeded `total`
        character(len=:), allocatable :: names  !! entry names, '|' before each new one
        integer(int64) :: cancel_at = huge(0_int64)
        logical :: cancelled = .false.
        integer :: calls_after_cancel = 0
    contains
        procedure :: update => record
    end type recorder

    integer, parameter :: text_size = 200000, random_size = 150000

contains

    !> Collect the progress tests.
    subroutine collect_progress_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('extract-and-test', test_extract_reports), &
            new_unittest('add', test_add_reports), &
            new_unittest('commit', test_commit_reports), &
            new_unittest('cancel-extract', test_cancel_extract), &
            new_unittest('cancel-extract-all', test_cancel_extract_all), &
            new_unittest('cancel-add', test_cancel_add), &
            new_unittest('cancel-commit', test_cancel_commit) ]
    end subroutine collect_progress_tests

    ! --- helpers ---------------------------------------------------------------

    !> Record one report.
    subroutine record(self, name, done, total, cancel)
        class(recorder), intent(inout) :: self  !! the recorder
        character(len=*), intent(in) :: name  !! entry being processed
        integer(int64), intent(in) :: done  !! bytes done so far
        integer(int64), intent(in) :: total  !! bytes in all
        logical, intent(inout) :: cancel  !! set to stop the operation
        if (self%cancelled) self%calls_after_cancel = self%calls_after_cancel + 1
        self%calls = self%calls + 1
        if (self%calls == 1) then
            self%first_done = done
            self%total = total
            self%names = ''
        else
            if (done < self%last_done) self%backwards = .true.
            if (total /= self%total) self%total_changed = .true.
        end if
        if (done > total) self%over = .true.
        if (index(self%names, '|'//name//'|') == 0) self%names = self%names//'|'//name//'|'
        self%last_done = done
        if (done >= self%cancel_at) then
            cancel = .true.
            self%cancelled = .true.
        end if
    end subroutine record

    !> Check the reports of one operation that succeeded with `total` bytes.
    subroutine check_complete(error, r, total, what)
        type(error_type), allocatable, intent(out) :: error  !! set if the check fails
        type(recorder), intent(in) :: r  !! the reports
        integer(int64), intent(in) :: total  !! expected total
        character(len=*), intent(in) :: what  !! the operation
        call check(error, r%calls > 0, what//': no reports'); if (allocated(error)) return
        call check(error, r%total, total, what//': total'); if (allocated(error)) return
        call check(error, .not. r%total_changed, what//': total changed'); if (allocated(error)) return
        call check(error, .not. r%backwards, what//': done went backwards'); if (allocated(error)) return
        call check(error, .not. r%over, what//': done over total'); if (allocated(error)) return
        call check(error, r%last_done, total, what//': last report')
    end subroutine check_complete

    !> Deterministic text and random bytes (no integer overflow).
    subroutine make_data(text, random)
        character(len=:), allocatable, intent(out) :: text  !! compressible
        integer(int8), allocatable, intent(out) :: random(:)  !! incompressible
        integer(int64) :: x
        integer :: i
        allocate(character(len=text_size) :: text)
        do i = 1, text_size
            text(i:i) = achar(97 + mod(mod(i, 7) * mod(i, 13), 7) + merge(0, 1, mod(i, 11) == 0))
        end do
        allocate(random(random_size))
        x = 12345
        do i = 1, random_size
            x = mod(x * 48271_int64, 2147483647_int64)
            random(i) = int(mod(x, 256_int64) - 128, int8)
        end do
    end subroutine make_data

    !> Write the test archive: a.txt (text), dir/, empty.txt, b.bin (random).
    subroutine make_archive(path, error)
        character(len=*), intent(in) :: path  !! archive to write
        type(error_type), allocatable, intent(out) :: error  !! set on failure
        type(zip_archive) :: z
        character(len=:), allocatable :: text
        integer(int8), allocatable :: random(:)
        integer :: ist
        call make_data(text, random)
        call z%open(path, mode='w', stat=ist)
        call check(error, ist, ZIP_OK, 'open for writing'); if (allocated(error)) return
        call z%add_string('a.txt', text)
        call z%add_dir('dir')
        call z%add_string('empty.txt', '')
        call z%add_bytes('b.bin', random, stat=ist)
        call check(error, ist, ZIP_OK, 'add'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close')
    end subroutine make_archive

    ! --- tests -----------------------------------------------------------------

    !> Extracting (one entry, all of them) and testing report their bytes.
    subroutine test_extract_reports(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        character(len=:), allocatable :: s, arc, dir
        integer :: ist
        arc = scratch('progress_extract.zip')
        dir = scratch('progress_extract_out')
        call make_archive(arc, error); if (allocated(error)) return

        call z%set_progress(r)   ! before open: it stays set
        call z%open(arc, stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return

        r = recorder()
        call z%extract('a.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'extract'); if (allocated(error)) return
        call check_complete(error, r, int(text_size, int64), 'extract'); if (allocated(error)) return
        call check(error, r%first_done, 0_int64, 'extract: first report at the start'); if (allocated(error)) return
        call check(error, r%calls > 3, 'extract: several reports for 200 kB'); if (allocated(error)) return
        call check(error, r%names, '|a.txt|', 'extract: name'); if (allocated(error)) return

        r = recorder()
        call z%extract_all(dir, stat=ist)
        call check(error, ist, ZIP_OK, 'extract_all'); if (allocated(error)) return
        call check_complete(error, r, int(text_size + random_size, int64), 'extract_all'); if (allocated(error)) return
        call check(error, r%names, '|a.txt||dir/||empty.txt||b.bin|', 'extract_all: names'); if (allocated(error)) return

        r = recorder()
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test'); if (allocated(error)) return
        call check_complete(error, r, int(text_size + random_size, int64), 'test'); if (allocated(error)) return

        ! Without a progress object nothing is reported.
        call z%set_progress()
        r = recorder()
        call z%test(stat=ist)
        call check(error, ist == ZIP_OK .and. r%calls == 0, 'no reports after set_progress()')
        call z%close()
    end subroutine test_extract_reports

    !> Adding reports the input's bytes: from memory, from a file, with
    !> both methods, and for data stored after compression did not help.
    subroutine test_add_reports(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        character(len=:), allocatable :: text, arc, file
        integer(int8), allocatable :: random(:)
        type(zip_entry) :: e
        integer :: ist
        arc = scratch('progress_add.zip')
        file = scratch('progress_add.bin')
        call make_data(text, random)
        call write_file_bytes(file, random)
        call z%open(arc, mode='w', stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%set_progress(r)

        r = recorder()
        call z%add_string('a.txt', text, stat=ist)
        call check(error, ist, ZIP_OK, 'add_string'); if (allocated(error)) return
        call check_complete(error, r, int(text_size, int64), 'add_string'); if (allocated(error)) return
        call check(error, r%names, '|a.txt|', 'add_string: name'); if (allocated(error)) return

        r = recorder()
        call z%add_string('z.txt', text, method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_OK, 'add_string (zstd)'); if (allocated(error)) return
        call check_complete(error, r, int(text_size, int64), 'add_string (zstd)'); if (allocated(error)) return

        ! Random data is read twice (compressed, then stored): done must not go back.
        r = recorder()
        call z%add_bytes('b.bin', random, stat=ist)
        call check(error, ist, ZIP_OK, 'add_bytes'); if (allocated(error)) return
        call check_complete(error, r, int(random_size, int64), 'add_bytes'); if (allocated(error)) return

        r = recorder()
        call z%add_file(file, as='c.bin', method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_OK, 'add_file'); if (allocated(error)) return
        call check_complete(error, r, int(random_size, int64), 'add_file'); if (allocated(error)) return

        r = recorder()
        call z%add_string('empty.txt', '', stat=ist)
        call check(error, ist, ZIP_OK, 'add empty'); if (allocated(error)) return
        call check_complete(error, r, 0_int64, 'add empty'); if (allocated(error)) return

        ! Closing in mode 'w' only writes the central directory: no reports.
        r = recorder()
        call z%close(stat=ist)
        call check(error, ist == ZIP_OK .and. r%calls == 0, 'close in mode w'); if (allocated(error)) return

        call z%set_progress()
        call z%open(arc, stat=ist)
        call z%get_entry(z%find('b.bin'), e)
        call check(error, e%method, zip_method_stored, 'b.bin stored'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'archive tests'); if (allocated(error)) return
        call z%close()
        call zip_delete_file(file, ist)
    end subroutine test_add_reports

    !> Committing a rewrite reports the compressed bytes copied, also from
    !> close in mode 'a'.
    subroutine test_commit_reports(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        type(zip_entry) :: e
        character(len=:), allocatable :: arc
        integer(int64) :: copied
        integer :: ist, i
        arc = scratch('progress_commit.zip')
        call make_archive(arc, error); if (allocated(error)) return
        call z%set_progress(r)
        call z%open(arc, mode='a', stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%remove('empty.txt')
        call z%add_string('new.txt', 'new entry')
        r = recorder()
        call z%commit(stat=ist)
        call check(error, ist, ZIP_OK, 'commit'); if (allocated(error)) return
        copied = 0
        do i = 1, z%count()
            call z%get_entry(i, e)
            copied = copied + e%compressed_size
        end do
        call check_complete(error, r, copied, 'commit'); if (allocated(error)) return
        call check(error, r%names, '|a.txt||dir/||b.bin||new.txt|', 'commit: names'); if (allocated(error)) return

        call z%rename('new.txt', 'renamed.txt')
        r = recorder()
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check_complete(error, r, copied, 'close'); if (allocated(error)) return
    end subroutine test_commit_reports

    !> A cancelled extraction leaves no file and no temporary file, and
    !> the operation reports nothing after the cancel.
    subroutine test_cancel_extract(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        character(len=:), allocatable :: arc, out, msg
        integer(int8), allocatable :: b(:)
        integer :: ist, k
        integer(int64), parameter :: at(2) = [0_int64, 1_int64]   ! at the start, and after the first piece
        arc = scratch('progress_cancel_extract.zip')
        out = scratch('progress_cancel_extract.out')
        call make_archive(arc, error); if (allocated(error)) return
        call z%open(arc, stat=ist)
        call z%set_progress(r)
        do k = 1, size(at)
            call zip_delete_file(out, ist)
            r = recorder(cancel_at=at(k))
            call z%extract('a.txt', to_file=out, stat=ist, errmsg=msg)
            call check(error, ist, ZIP_ERR_CANCELLED, 'extract to file'); if (allocated(error)) return
            call check(error, index(msg, 'cancelled') == 1, 'message: '//msg); if (allocated(error)) return
            call check(error, .not. zip_file_exists(out), 'no output file'); if (allocated(error)) return
            call check(error, .not. zip_file_exists(out//'.zip-fortran-tmp'), 'no temporary file'); if (allocated(error)) return
            call check(error, r%calls_after_cancel, 0, 'no reports after cancel'); if (allocated(error)) return
            r = recorder(cancel_at=at(k))
            call z%extract('b.bin', to_bytes=b, stat=ist)
            call check(error, ist, ZIP_ERR_CANCELLED, 'extract to bytes'); if (allocated(error)) return
            call check(error, .not. allocated(b), 'no bytes'); if (allocated(error)) return
        end do
        ! The archive is still usable.
        call z%set_progress()
        call z%extract('a.txt', to_file=out, stat=ist)
        call check(error, ist, ZIP_OK, 'extract after cancel'); if (allocated(error)) return
        call check(error, size(read_file_bytes(out)), text_size, 'extracted size')
        call z%close()
        call zip_delete_file(out, ist)
        call check(error, zip_error_name(ZIP_ERR_CANCELLED), 'cancelled')
    end subroutine test_cancel_extract

    !> Cancelling extract_all keeps the files written before; with
    !> remove=.true. only those entries are removed.
    subroutine test_cancel_extract_all(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        character(len=:), allocatable :: arc, dir
        integer :: ist
        arc = scratch('progress_cancel_all.zip')
        dir = scratch('progress_cancel_all_out')
        call make_archive(arc, error); if (allocated(error)) return
        call zip_delete_file(dir//'/a.txt', ist)
        call zip_delete_file(dir//'/b.bin', ist)
        call z%set_progress(r)
        call z%open(arc, mode='a', stat=ist)
        ! Stop in b.bin, after a.txt, dir/ and empty.txt.
        r = recorder(cancel_at=int(text_size + 1, int64))
        call z%extract_all(dir, remove=.true., stat=ist)
        call check(error, ist, ZIP_ERR_CANCELLED, 'extract_all'); if (allocated(error)) return
        call check(error, size(read_file_bytes(dir//'/a.txt')), text_size, 'a.txt written'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(dir//'/b.bin'), 'b.bin not written'); if (allocated(error)) return
        call check(error, z%count(), 1, 'only b.bin left'); if (allocated(error)) return
        call check(error, z%has_entry('b.bin'), 'b.bin left'); if (allocated(error)) return
        call z%set_progress()
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call z%open(arc, stat=ist)
        call z%test(stat=ist)
        call check(error, ist == ZIP_OK .and. z%count() == 1, 'archive after cancel')
        call z%close()
    end subroutine test_cancel_extract_all

    !> A cancelled add leaves the entry out, and the archive usable: with
    !> deflate and Zstandard, at the start and part-way.
    subroutine test_cancel_add(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        character(len=:), allocatable :: arc, text
        integer(int8), allocatable :: random(:)
        integer :: ist, k
        integer, parameter :: methods(2) = [zip_method_deflated, zip_method_zstd]
        arc = scratch('progress_cancel_add.zip')
        call make_data(text, random)
        call z%open(arc, mode='w', stat=ist)
        call z%add_string('first.txt', 'first')
        call z%set_progress(r)
        do k = 1, 4
            r = recorder(cancel_at=merge(0_int64, 70000_int64, k <= 2))
            call z%add_string('cancelled.txt', text, method=methods(mod(k - 1, 2) + 1), stat=ist)
            call check(error, ist, ZIP_ERR_CANCELLED, 'add'); if (allocated(error)) return
            call check(error, r%calls_after_cancel, 0, 'no reports after cancel'); if (allocated(error)) return
            call check(error, .not. z%has_entry('cancelled.txt'), 'entry left out'); if (allocated(error)) return
        end do
        call z%set_progress()
        call z%add_bytes('last.bin', random, stat=ist)
        call check(error, ist, ZIP_OK, 'add after cancel'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call z%open(arc, stat=ist)
        call z%test(stat=ist)
        call check(error, ist == ZIP_OK .and. z%count() == 2, 'archive after cancel')
        call z%close()
    end subroutine test_cancel_add

    !> A cancelled commit leaves the file unchanged and the edits pending.
    subroutine test_cancel_commit(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(recorder), target :: r
        character(len=:), allocatable :: arc
        integer(int8), allocatable :: before(:)
        integer :: ist
        arc = scratch('progress_cancel_commit.zip')
        call make_archive(arc, error); if (allocated(error)) return
        before = read_file_bytes(arc)
        call z%open(arc, mode='a', stat=ist)
        call z%remove('a.txt')
        call z%add_string('new.txt', 'new entry')
        call z%set_progress(r)
        r = recorder(cancel_at=1_int64)
        call z%commit(stat=ist)
        call check(error, ist, ZIP_ERR_CANCELLED, 'commit'); if (allocated(error)) return
        call check(error, r%calls_after_cancel, 0, 'no reports after cancel'); if (allocated(error)) return
        call check(error, all(read_file_bytes(arc) == before), 'file unchanged'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(arc//'.zip-fortran-tmp'), 'no temporary file'); if (allocated(error)) return
        call check(error, z%is_open() .and. .not. z%has_entry('a.txt') .and. z%has_entry('new.txt'), &
                   'edits still pending'); if (allocated(error)) return
        ! A cancelled close also leaves the file as it was, and closes the archive.
        r = recorder(cancel_at=0_int64)
        call z%close(stat=ist)
        call check(error, ist, ZIP_ERR_CANCELLED, 'close'); if (allocated(error)) return
        call check(error, .not. z%is_open(), 'closed'); if (allocated(error)) return
        call check(error, all(read_file_bytes(arc) == before), 'file unchanged by close'); if (allocated(error)) return
        ! Without cancelling, the same edits commit.
        call z%set_progress()
        call z%open(arc, mode='a', stat=ist)
        call z%remove('a.txt')
        call z%add_string('new.txt', 'new entry')
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call z%open(arc, stat=ist)
        call z%test(stat=ist)
        call check(error, ist == ZIP_OK .and. z%has_entry('new.txt') .and. .not. z%has_entry('a.txt'), 'committed')
        call z%close()
    end subroutine test_cancel_commit

end module test_progress
