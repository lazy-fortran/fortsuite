program p
  implicit none
  type t
    integer :: i
    character(:), allocatable :: c
  end type
  type(t) :: x
  x = t(2, f())
  print *, x%c
contains
  function f() result(r)
    character(:), allocatable :: r
    r = 'abcd'
  end function
end program
