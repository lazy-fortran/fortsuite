module m
contains
  subroutine s(a, n)
    integer, value :: n
    integer, value :: a(n)
    a = 0
  end subroutine
  subroutine t(c)
    character(*), value :: c
    c = 'zz'
  end subroutine
end module
program p
  use m
  integer :: a(3) = [1,2,3]
  character(2) :: c = 'ab'
  call s(a, 3)
  call t(c)
  print *, a, c
end program
