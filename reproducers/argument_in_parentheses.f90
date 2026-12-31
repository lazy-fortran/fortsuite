program p
  character(3) :: b = 'abc'
  call s(b, (b))
  print *, b
contains
  subroutine s(x, y)
    character(*), intent(out) :: x
    character(*), intent(in) :: y
    x = 'zzz'
    x = y
  end subroutine
end program
