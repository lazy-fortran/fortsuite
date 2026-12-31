program p
  implicit none
  intrinsic :: sin
  procedure(sin), pointer :: f
  f => sin
  print *, f(0.0)
end program
