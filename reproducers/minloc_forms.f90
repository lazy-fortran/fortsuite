program p
  integer :: a(4) = [3,1,2,0]
  print *, minloc(a, a > 0, 8), maxloc(a, a < 3, 8), minloc(a, a > 0), minloc(a, a>0, 4, .true.)
end program
