program p
  type t(k)
    integer, kind :: k = 4
    integer(k) :: i
  end type
  type, extends(t) :: u
    integer :: j
  end type
  type(u(4)) :: x
  x = u(4)(t=t(4)(1), j=2)
  print *, x%i, x%j
end program
