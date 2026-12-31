module m
  implicit none
  type base
    integer :: i = 5
  end type
  type t
    procedure(f), pointer, nopass :: q
  end type
  type u
    type(t) :: o
  end type
contains
  function f(k)
    integer :: k
    class(base), pointer :: f
    allocate (f)
    f%i = k
  end function
end module
program p
  use m
  implicit none
  type(base) :: x
  type(u) :: v
  v%o%q => f
  x = v%o%q(3)
  print *, x%i
end program
