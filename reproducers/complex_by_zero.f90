program p
  use, intrinsic :: ieee_arithmetic
  complex :: z = (1.0, 1.0)
  z = z/0.0
  print *, ieee_is_nan(real(z)), ieee_is_nan(aimag(z))
end program
