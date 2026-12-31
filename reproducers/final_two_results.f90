module m
  type t
    integer :: i = 0
  contains
    final :: f
  end type
contains
  subroutine f(x)
    type(t), intent(inout) :: x
    print *, 'final', x%i
  end subroutine
  function g(i) result(r)
    integer, intent(in) :: i
    type(t) :: r
    r%i = i
  end function
  integer function add(a, b)
    type(t), intent(in) :: a, b
    add = a%i + b%i
  end function
end module
program p
  use m
  integer :: k
  k = add(g(1), g(2))
  print *, 'after', k
end program
