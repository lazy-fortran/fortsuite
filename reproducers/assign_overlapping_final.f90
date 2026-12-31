module m
  type t
    integer, allocatable :: z
  contains
    final :: f
  end type
contains
  impure elemental subroutine f(x)
    type(t), intent(inout) :: x
  end subroutine
end module
program p
  use m
  type(t) :: w(2)
  allocate (w(1)%z, source=1)
  allocate (w(2)%z, source=2)
  w = w([2, 1])
  print *, w(1)%z, w(2)%z
end program
