program p
  integer :: a(4) = [3,1,2,0]
  print *, minloc(a, a > 0, 8), findloc(a, 2, a > 0, 8, .true.)
end program
