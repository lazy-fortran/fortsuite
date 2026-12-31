program p
  complex :: z = (1.0, -0.0), w
  real :: r = 0.0
  w = z*2.0
  print *, sign(1.0, real(w)), sign(1.0, aimag(w))
  w = z*r
  print *, sign(1.0, real(w)), sign(1.0, aimag(w))
end program
