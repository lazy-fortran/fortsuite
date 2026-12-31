program p
  integer :: k, h = huge(1), n = 0
  do k = h - 1, h
    n = n + 1
  end do
  print *, n
end program
