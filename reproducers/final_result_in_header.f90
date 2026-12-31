module m
  type t
    integer, allocatable :: z
  contains
    final :: f
  end type
  integer :: n = 0
contains
  subroutine f(x)
    type(t), intent(inout) :: x
    n = n + 1
  end subroutine
  function g() result(r)
    type(t) :: r
    allocate (r%z, source=1)
  end function
  integer function v(x)
    type(t), intent(in) :: x
    v = x%z
  end function
end module
program p
  use m
  integer :: k
  select case (v(g()))
  case (1)
  end select
  if (v(g()) == 1) then
  end if
  do k = 1, v(g())
  end do
  print *, n
end program
