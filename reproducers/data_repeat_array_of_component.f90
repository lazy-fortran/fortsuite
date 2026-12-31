program p
  type t
    integer :: count(2)
  end type
  type(t), parameter :: q(2) = [t([1,2]), t([3,4])]
  integer :: a(4)
  data a / q(2)%count(2)*10 /
  print *, a
end program
