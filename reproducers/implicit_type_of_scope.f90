module m
  type t
    integer :: a
  end type
contains
  subroutine s()
    implicit type(t) (x)
    type t
      real :: b
    end type
    x%b = 1.5
    print *, x%b
  end subroutine
end module
program p
  use m
  call s()
end program
