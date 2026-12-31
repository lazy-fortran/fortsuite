program p
  integer :: k, h = huge(1)
  integer, allocatable :: a(:)
  a = [(k, k = h - 1, h)]
  print *, size(a)
end program
