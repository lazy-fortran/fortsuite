module m
  type t
    integer :: i = 1
  end type
  type(t), target :: x
  type(t), pointer, protected :: q => x
end module
program p
  use m
  q%i = 2
  print *, x%i
end program
