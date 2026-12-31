module m
  integer, target :: x(2) = 1
  integer, pointer, protected :: q(:) => x
end module
program p
  use m
  q(1) = 2
  print *, x
end program
