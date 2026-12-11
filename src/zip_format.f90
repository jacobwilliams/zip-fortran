!> ZIP records: parsing, validation and DOS date/time conversion.
!>
!> Every length and offset read from an archive is untrusted. Each is checked
!> against the buffer or file it points into before use; a failed check is a
!> ZIP_ERR_FORMAT error, never an out-of-bounds access.
module zip_format
    use zip_kinds
    use zip_errors, only: zip_error, ZIP_ERR_FORMAT, ZIP_ERR_NOT_ZIP, ZIP_ERR_UNSUPPORTED
    use zip_bytes, only: get_u16, get_u32, put_u16, put_u32, read_at, bytes_to_string, string_to_bytes
    use zip_path, only: cp437_to_utf8
    implicit none
    private

    !> A calendar date and time, as stored in ZIP (local time, 2-second resolution).
    type, public :: zip_datetime
        integer :: year   = 1980
        integer :: month  = 1
        integer :: day    = 1
        integer :: hour   = 0
        integer :: minute = 0
        integer :: second = 0
    end type zip_datetime

    !> End-of-central-directory record.
    type, public :: eocd_record
        integer(int64) :: offset = 0           !! 0-based position of the record in the file
        integer :: disk = 0
        integer :: cd_disk = 0
        integer :: entries_on_disk = 0
        integer :: entries_total = 0
        integer(int64) :: cd_size = 0
        integer(int64) :: cd_offset = 0        !! as stored (before any prefix correction)
        character(len=:), allocatable :: comment
    end type eocd_record

    !> Central directory file header.
    type, public :: central_record
        integer :: version_made_by = 0
        integer :: version_needed = 0
        integer :: flags = 0
        integer :: method = 0
        integer :: dos_time = 0
        integer :: dos_date = 0
        integer(int64) :: crc = 0
        integer(int64) :: csize = 0            !! compressed size
        integer(int64) :: usize = 0            !! uncompressed size
        integer :: disk_start = 0
        integer :: internal_attr = 0
        integer(int64) :: external_attr = 0
        integer(int64) :: local_offset = 0     !! 0-based, already corrected for any prefix
        character(len=:), allocatable :: name      !! UTF-8 name (converted from CP437 if not flagged UTF-8)
        character(len=:), allocatable :: raw_name  !! name bytes exactly as stored
        character(len=:), allocatable :: comment   !! UTF-8 comment (converted like the name)
        integer(int8), allocatable :: extra(:)
    end type central_record

    public :: dos_to_datetime, datetime_to_dos
    public :: find_eocd
    public :: parse_central_directory
    public :: read_local_header
    public :: local_header_bytes, central_header_bytes, eocd_bytes

contains

    ! ------------------------------------------------------------------------
    ! DOS date/time
    ! ------------------------------------------------------------------------

    !> Decode a DOS time and date into a calendar date/time.
    pure function dos_to_datetime(dos_time, dos_date) result(dt)
        integer, intent(in) :: dos_time  !! DOS time: hour<<11 | minute<<5 | second/2
        integer, intent(in) :: dos_date  !! DOS date: (year-1980)<<9 | month<<5 | day
        type(zip_datetime) :: dt
        dt%second = 2 * iand(dos_time, 31)
        dt%minute = iand(shiftr(dos_time, 5), 63)
        dt%hour   = iand(shiftr(dos_time, 11), 31)
        dt%day    = iand(dos_date, 31)
        dt%month  = iand(shiftr(dos_date, 5), 15)
        dt%year   = 1980 + iand(shiftr(dos_date, 9), 127)
    end function dos_to_datetime

    !> Encode a date/time in DOS format. Years outside 1980..2107 are clamped,
    !> and seconds are rounded down to an even number (DOS resolution).
    pure subroutine datetime_to_dos(dt, dos_time, dos_date)
        type(zip_datetime), intent(in) :: dt  !! date/time to encode
        integer, intent(out) :: dos_time  !! DOS time: hour<<11 | minute<<5 | second/2
        integer, intent(out) :: dos_date  !! DOS date: (year-1980)<<9 | month<<5 | day
        integer :: year
        year = min(max(dt%year, 1980), 2107)
        dos_date = ior(ior(shiftl(year - 1980, 9), shiftl(min(max(dt%month, 1), 12), 5)), min(max(dt%day, 1), 31))
        dos_time = ior(ior(shiftl(min(max(dt%hour, 0), 23), 11), shiftl(min(max(dt%minute, 0), 59), 5)), &
                       min(max(dt%second, 0), 59) / 2)
    end subroutine datetime_to_dos

    ! ------------------------------------------------------------------------
    ! End of central directory
    ! ------------------------------------------------------------------------

    !> Locate and parse the end-of-central-directory record.
    !>
    !> The record is at most 22 + 65535 bytes from the end of the file. We
    !> search backwards for its signature, preferring a record whose comment
    !> ends exactly at end of file; failing that, the last one whose comment
    !> fits (tolerates trailing junk).
    subroutine find_eocd(unit, file_size, eocd, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        type(eocd_record), intent(out) :: eocd  !! the record found
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8), allocatable :: tail(:)
        integer(int64) :: tail_start
        integer :: n, p, found, clen

        if (file_size < eocd_size) then
            call err%set(ZIP_ERR_NOT_ZIP, 'file is too small to be a ZIP archive')
            return
        end if

        n = int(min(file_size, int(eocd_size + max_comment_len, int64)))
        tail_start = file_size - n
        allocate(tail(n))
        call read_at(unit, file_size, tail_start, tail, err)
        if (.not. err%ok()) return

        found = 0
        ! Pass 1: comment ends exactly at end of file.
        do p = n - eocd_size + 1, 1, -1
            if (get_u32(tail, p) /= sig_eocd) cycle
            if (p - 1 + eocd_size + get_u16(tail, p + 20) == n) then
                found = p
                exit
            end if
        end do
        ! Pass 2: comment fits, with junk after it.
        if (found == 0) then
            do p = n - eocd_size + 1, 1, -1
                if (get_u32(tail, p) /= sig_eocd) cycle
                if (p - 1 + eocd_size + get_u16(tail, p + 20) <= n) then
                    found = p
                    exit
                end if
            end do
        end if
        if (found == 0) then
            call err%set(ZIP_ERR_NOT_ZIP, 'no end-of-central-directory record')
            return
        end if

        p = found
        eocd%offset          = tail_start + p - 1
        eocd%disk            = get_u16(tail, p + 4)
        eocd%cd_disk         = get_u16(tail, p + 6)
        eocd%entries_on_disk = get_u16(tail, p + 8)
        eocd%entries_total   = get_u16(tail, p + 10)
        eocd%cd_size         = get_u32(tail, p + 12)
        eocd%cd_offset       = get_u32(tail, p + 16)
        clen                 = get_u16(tail, p + 20)
        eocd%comment         = bytes_to_string(tail(p + eocd_size : p + eocd_size + clen - 1))

        ! ZIP64: a locator immediately precedes the EOCD, or fields hold the
        ! "see ZIP64 record" sentinel.
        if (eocd%offset >= zip64_locator_size) then
            if (p > zip64_locator_size) then
                if (get_u32(tail, p - zip64_locator_size) == sig_zip64_locator) then
                    call err%set(ZIP_ERR_UNSUPPORTED, 'ZIP64 archives are not supported yet')
                    return
                end if
            end if
        end if
        if (eocd%cd_size == max_u32 .or. eocd%cd_offset == max_u32 .or. eocd%entries_total == max_u16) then
            call err%set(ZIP_ERR_UNSUPPORTED, 'ZIP64 archives are not supported yet')
            return
        end if

        if (eocd%disk /= 0 .or. eocd%cd_disk /= 0 .or. eocd%entries_on_disk /= eocd%entries_total) then
            call err%set(ZIP_ERR_UNSUPPORTED, 'multi-disk (split) archives are not supported')
            return
        end if
    end subroutine find_eocd

    ! ------------------------------------------------------------------------
    ! Central directory
    ! ------------------------------------------------------------------------

    !> Read and parse the whole central directory.
    !>
    !> On return `cd_start` is the true 0-based offset of the central directory
    !> and every record's `local_offset` has been corrected by the size of any
    !> data prepended to the archive (e.g. a self-extractor stub).
    subroutine parse_central_directory(unit, file_size, eocd, records, cd_start, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        type(eocd_record), intent(in) :: eocd  !! the archive's end-of-central-directory record
        type(central_record), allocatable, intent(out) :: records(:)  !! one record per entry, in archive order
        integer(int64), intent(out) :: cd_start  !! actual 0-based offset of the central directory
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8), allocatable :: cd(:)
        integer(int64) :: prefix
        integer :: i, p

        cd_start = 0
        allocate(records(0))

        ! The central directory sits immediately before the EOCD. Comparing
        ! where it is with where the EOCD says it is gives the prefix length.
        if (eocd%cd_size > eocd%offset) then
            call err%set(ZIP_ERR_FORMAT, 'central directory size is larger than the file')
            return
        end if
        cd_start = eocd%offset - eocd%cd_size
        prefix = cd_start - eocd%cd_offset
        if (prefix < 0) then
            call err%set(ZIP_ERR_FORMAT, 'central directory offset is past its actual position')
            return
        end if
        if (int(eocd%entries_total, int64) * central_header_size > eocd%cd_size) then
            call err%set(ZIP_ERR_FORMAT, 'entry count does not fit in the central directory')
            return
        end if

        allocate(cd(eocd%cd_size))
        call read_at(unit, file_size, cd_start, cd, err)
        if (.not. err%ok()) return

        deallocate(records)
        allocate(records(eocd%entries_total))
        p = 1
        do i = 1, eocd%entries_total
            call parse_central_header(cd, p, records(i), err)
            if (.not. err%ok()) then
                err%message = err%message//' (central directory entry '//itoa(i)//')'
                return
            end if
            records(i)%local_offset = records(i)%local_offset + prefix
            if (records(i)%local_offset > cd_start - local_header_size) then
                call err%set(ZIP_ERR_FORMAT, 'local header offset out of range for "'//records(i)%name//'"')
                return
            end if
        end do
    end subroutine parse_central_directory

    !> Parse one central header starting at cd(p); advance p past it.
    subroutine parse_central_header(cd, p, rec, err)
        integer(int8), intent(in) :: cd(:)  !! the whole central directory
        integer, intent(inout) :: p  !! in: 1-based start of the header; out: start of the next one
        type(central_record), intent(out) :: rec  !! the parsed header
        type(zip_error), intent(inout) :: err  !! set on failure

        integer :: n_name, n_extra, n_comment, q

        if (p + central_header_size - 1 > size(cd)) then
            call err%set(ZIP_ERR_FORMAT, 'central directory is truncated')
            return
        end if
        if (get_u32(cd, p) /= sig_central_header) then
            call err%set(ZIP_ERR_FORMAT, 'bad central header signature')
            return
        end if
        rec%version_made_by = get_u16(cd, p + 4)
        rec%version_needed  = get_u16(cd, p + 6)
        rec%flags           = get_u16(cd, p + 8)
        rec%method          = get_u16(cd, p + 10)
        rec%dos_time        = get_u16(cd, p + 12)
        rec%dos_date        = get_u16(cd, p + 14)
        rec%crc             = get_u32(cd, p + 16)
        rec%csize           = get_u32(cd, p + 20)
        rec%usize           = get_u32(cd, p + 24)
        n_name              = get_u16(cd, p + 28)
        n_extra             = get_u16(cd, p + 30)
        n_comment           = get_u16(cd, p + 32)
        rec%disk_start      = get_u16(cd, p + 34)
        rec%internal_attr   = get_u16(cd, p + 36)
        rec%external_attr   = get_u32(cd, p + 38)
        rec%local_offset    = get_u32(cd, p + 42)

        q = p + central_header_size
        if (q - 1 + n_name + n_extra + n_comment > size(cd)) then
            call err%set(ZIP_ERR_FORMAT, 'central header fields extend past the central directory')
            return
        end if
        rec%raw_name = bytes_to_string(cd(q : q + n_name - 1))
        q = q + n_name
        rec%extra = cd(q : q + n_extra - 1)
        q = q + n_extra
        rec%comment = bytes_to_string(cd(q : q + n_comment - 1))
        p = q + n_comment
        if (btest(rec%flags, flag_utf8)) then
            rec%name = rec%raw_name
        else
            rec%name = cp437_to_utf8(rec%raw_name)
            rec%comment = cp437_to_utf8(rec%comment)
        end if

        if (rec%csize == max_u32 .or. rec%usize == max_u32 .or. rec%local_offset == max_u32) then
            call err%set(ZIP_ERR_UNSUPPORTED, 'ZIP64 entries are not supported yet: "'//rec%name//'"')
            return
        end if
    end subroutine parse_central_header

    ! ------------------------------------------------------------------------
    ! Local header
    ! ------------------------------------------------------------------------

    !> Read the local header of `rec`, check it agrees with the central
    !> directory, and return the 0-based offset of the entry's data.
    !> The data must lie entirely before the central directory.
    subroutine read_local_header(unit, file_size, cd_start, rec, data_offset, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        integer(int64), intent(in) :: cd_start  !! 0-based offset of the central directory
        type(central_record), intent(in) :: rec  !! central directory record of the entry
        integer(int64), intent(out) :: data_offset  !! 0-based offset of the entry's data (-1 on failure)
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8) :: hdr(local_header_size)
        integer(int8), allocatable :: name(:)
        integer :: n_name, n_extra, flags

        data_offset = -1
        call read_at(unit, file_size, rec%local_offset, hdr, err)
        if (.not. err%ok()) return
        if (get_u32(hdr, 1) /= sig_local_header) then
            call err%set(ZIP_ERR_FORMAT, 'bad local header signature for "'//rec%name//'"')
            return
        end if
        flags   = get_u16(hdr, 7)
        n_name  = get_u16(hdr, 27)
        n_extra = get_u16(hdr, 29)

        data_offset = rec%local_offset + local_header_size + n_name + n_extra
        if (data_offset > cd_start .or. rec%csize > cd_start - data_offset) then
            call err%set(ZIP_ERR_FORMAT, 'data of "'//rec%name//'" overlaps the central directory')
            return
        end if

        allocate(name(n_name))
        call read_at(unit, file_size, rec%local_offset + local_header_size, name, err)
        if (.not. err%ok()) return
        if (n_name /= len(rec%raw_name) .or. bytes_to_string(name) /= rec%raw_name) then
            call err%set(ZIP_ERR_FORMAT, 'local header name does not match central directory for "'//rec%name//'"')
            return
        end if
        if (get_u16(hdr, 9) /= rec%method) then
            call err%set(ZIP_ERR_FORMAT, 'local header method does not match central directory for "'//rec%name//'"')
            return
        end if
        ! Without a data descriptor the local CRC and sizes must also agree.
        if (.not. btest(flags, flag_data_descriptor)) then
            if (get_u32(hdr, 15) /= rec%crc .or. get_u32(hdr, 19) /= rec%csize .or. get_u32(hdr, 23) /= rec%usize) then
                ! ZIP64 local headers hold 0xFFFFFFFF here: handled in a later phase.
                call err%set(ZIP_ERR_FORMAT, 'local header CRC/sizes do not match central directory for "'//rec%name//'"')
                return
            end if
        end if
    end subroutine read_local_header

    ! ------------------------------------------------------------------------
    ! Serialization (writing)
    ! ------------------------------------------------------------------------

    !> Local file header for `rec` (no extra field).
    pure function local_header_bytes(rec) result(b)
        type(central_record), intent(in) :: rec  !! the entry; raw_name is written
        integer(int8), allocatable :: b(:)
        allocate(b(local_header_size + len(rec%raw_name)))
        call put_u32(b, 1, sig_local_header)
        call put_u16(b, 5, int(rec%version_needed, int32))
        call put_u16(b, 7, int(rec%flags, int32))
        call put_u16(b, 9, int(rec%method, int32))
        call put_u16(b, 11, int(rec%dos_time, int32))
        call put_u16(b, 13, int(rec%dos_date, int32))
        call put_u32(b, 15, rec%crc)
        call put_u32(b, 19, rec%csize)
        call put_u32(b, 23, rec%usize)
        call put_u16(b, 27, int(len(rec%raw_name), int32))
        call put_u16(b, 29, 0_int32)
        b(local_header_size + 1:) = string_to_bytes(rec%raw_name)
    end function local_header_bytes

    !> Central directory header for `rec` (no extra field or comment).
    pure function central_header_bytes(rec) result(b)
        type(central_record), intent(in) :: rec  !! the entry; raw_name is written
        integer(int8), allocatable :: b(:)
        allocate(b(central_header_size + len(rec%raw_name)))
        call put_u32(b, 1, sig_central_header)
        call put_u16(b, 5, int(rec%version_made_by, int32))
        call put_u16(b, 7, int(rec%version_needed, int32))
        call put_u16(b, 9, int(rec%flags, int32))
        call put_u16(b, 11, int(rec%method, int32))
        call put_u16(b, 13, int(rec%dos_time, int32))
        call put_u16(b, 15, int(rec%dos_date, int32))
        call put_u32(b, 17, rec%crc)
        call put_u32(b, 21, rec%csize)
        call put_u32(b, 25, rec%usize)
        call put_u16(b, 29, int(len(rec%raw_name), int32))
        call put_u16(b, 31, 0_int32)
        call put_u16(b, 33, 0_int32)
        call put_u16(b, 35, 0_int32)
        call put_u16(b, 37, int(rec%internal_attr, int32))
        call put_u32(b, 39, rec%external_attr)
        call put_u32(b, 43, rec%local_offset)
        b(central_header_size + 1:) = string_to_bytes(rec%raw_name)
    end function central_header_bytes

    !> End-of-central-directory record.
    pure function eocd_bytes(n_entries, cd_size, cd_offset, comment) result(b)
        integer, intent(in) :: n_entries  !! number of entries (at most 65535)
        integer(int64), intent(in) :: cd_size  !! size of the central directory in bytes
        integer(int64), intent(in) :: cd_offset  !! 0-based offset of the central directory
        character(len=*), intent(in) :: comment  !! archive comment (at most 65535 bytes)
        integer(int8), allocatable :: b(:)
        allocate(b(eocd_size + len(comment)))
        call put_u32(b, 1, sig_eocd)
        call put_u16(b, 5, 0_int32)
        call put_u16(b, 7, 0_int32)
        call put_u16(b, 9, int(n_entries, int32))
        call put_u16(b, 11, int(n_entries, int32))
        call put_u32(b, 13, cd_size)
        call put_u32(b, 17, cd_offset)
        call put_u16(b, 21, int(len(comment), int32))
        b(eocd_size + 1:) = string_to_bytes(comment)
    end function eocd_bytes

    !> Decimal representation of an integer, without padding.
    pure function itoa(i) result(s)
        integer, intent(in) :: i  !! value to format
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module zip_format
