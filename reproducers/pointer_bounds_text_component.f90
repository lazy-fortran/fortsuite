program p
  implicit none
  type t
    character(1), pointer :: q(:)
  end type
  type(t) :: x(2)
  x(2)%q(2:4) => f()
  print *, lbound(x(2)%q), x(2)%q
contains
  function f()
    character(1), pointer :: f(:)
    allocate (f(3))
    f = ['a', 'b', 'c']
  end function
end program
