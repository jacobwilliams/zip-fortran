!> Kinds and ZIP format constants (PKWARE APPNOTE.TXT).
module zip_kinds
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
    implicit none
    private

    public :: int8, int16, int32, int64

    ! --- record signatures -------------------------------------------------
    integer(int64), parameter, public :: sig_local_header    = int(z'04034B50', int64)
    integer(int64), parameter, public :: sig_central_header  = int(z'02014B50', int64)
    integer(int64), parameter, public :: sig_eocd            = int(z'06054B50', int64)
    integer(int64), parameter, public :: sig_zip64_eocd      = int(z'06064B50', int64)
    integer(int64), parameter, public :: sig_zip64_locator   = int(z'07064B50', int64)
    integer(int64), parameter, public :: sig_data_descriptor = int(z'08074B50', int64)

    ! --- fixed record sizes (bytes, excluding variable-length fields) -------
    integer, parameter, public :: local_header_size   = 30
    integer, parameter, public :: central_header_size = 46
    integer, parameter, public :: eocd_size           = 22
    integer, parameter, public :: zip64_eocd_size     = 56
    integer, parameter, public :: zip64_locator_size  = 20

    ! --- limits ------------------------------------------------------------
    integer, parameter, public :: max_u16 = 65535
    integer(int64), parameter, public :: max_u32 = int(z'FFFFFFFF', int64)
    integer, parameter, public :: max_comment_len = max_u16

    ! --- compression methods -----------------------------------------------
    integer, parameter, public :: zip_method_stored   = 0
    integer, parameter, public :: zip_method_deflated = 8
    integer, parameter, public :: zip_method_zstd     = 93  !! Zstandard (APPNOTE 6.3.8)

    ! --- general-purpose flag bits -------------------------------------------
    integer, parameter, public :: flag_encrypted         = 0
    integer, parameter, public :: flag_data_descriptor   = 3
    integer, parameter, public :: flag_strong_encryption = 6
    integer, parameter, public :: flag_utf8              = 11

    !> Size of the I/O chunks used when streaming entry data.
    integer, parameter, public :: zip_chunk_size = 65536

end module zip_kinds
