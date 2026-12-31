module m
  type t
    integer :: i = 0
  contains
    final :: f
  end type
contains
  subroutine f(x)
    type(t), intent(inout) :: x
    print *, 'final'
  end subroutine
  function g() result(r)
    type(t) :: r
    r%i = 1
  end function
  integer function n(x)
    type(t), intent(in) :: x
    n = x%i
  end function
end module
program p
  use m
  if (n(g()) == 1) then
    print *, 'block'
  end if
end program
