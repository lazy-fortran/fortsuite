program p
  implicit none
  call s([' a', ' b'])
contains
  subroutine s(x)
    character(*) :: x(:)
    print *, size(adjustl(x))
  end subroutine
end program
