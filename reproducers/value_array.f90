program p
  integer :: a(2) = 1
  call s(a)
  print *, a
contains
  subroutine s(x)
    integer, value :: x(:)
    x = 5
  end subroutine
end program
