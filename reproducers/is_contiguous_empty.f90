program p
  integer, target :: x(6)
  integer :: n = 0
  print *, is_contiguous(x(1:n:2)), is_contiguous(x(1:n))
end program
