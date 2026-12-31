program p
  integer, target :: x(3) = [1, 2, 3]
  integer, allocatable :: a(:), b(:)
  allocate (a, source=f())
  b = f()
  print *, lbound(f()), lbound(a), lbound(b)
contains
  function f() result(r)
    integer, pointer :: r(:)
    r(5:7) => x
  end function
end program
