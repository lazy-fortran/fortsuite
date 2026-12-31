program p
  integer, target :: x(4)
  print *, is_contiguous(x(1:1:2))
end program
