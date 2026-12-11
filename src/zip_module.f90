module zip_fortran
  implicit none
  private

  public :: say_hello
contains
  subroutine say_hello
    print *, "Hello, zip-fortran!"
  end subroutine say_hello
end module zip_fortran
