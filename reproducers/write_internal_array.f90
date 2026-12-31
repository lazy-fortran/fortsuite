program p
  character(16) :: c(3)
  c = ''
  write (c, *) 1, 2, 3
  print '(3a)', c
end program
