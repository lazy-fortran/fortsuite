program p
  integer :: a = 1, b(2) = 2
  type t
    integer :: i, j
  end type
  type(t) :: x = t(1, 2)
  namelist /n/ a, b, x
  character(40) :: c(8) = ''
  write (c, n)
  print '(a)', c
end program
