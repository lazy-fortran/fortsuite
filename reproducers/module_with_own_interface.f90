module m
  interface
    integer function f(i)
      integer, intent(in) :: i
    end function
  end interface
end module
integer function f(i)
  use m
  integer, intent(in) :: i
  f = i + 1
end function
program p
  use m
  print *, f(1)
end program
