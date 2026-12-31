program p
  type t
    integer :: n
  end type
  type(t), parameter :: q = t(2)
  integer :: a(2)
  data a / q%n*10 /
  print *, a
end program
