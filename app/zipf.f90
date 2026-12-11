!> zipf: command-line front end for zip-fortran (placeholder until Phase 6).
program zipf
    use zip_fortran, only: zip_fortran_version
    implicit none

    print '(a)', 'zipf (zip-fortran '//zip_fortran_version//')'
end program zipf
