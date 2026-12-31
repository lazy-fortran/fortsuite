program p
  character(:), allocatable :: c(:)
  allocate (character(5) :: c(2))
  c = 'ab'
  print *, len(c)
end program
