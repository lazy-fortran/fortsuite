program p
  implicit none
  type t
    character(2), allocatable :: c
  end type
  character(2), allocatable :: s
  type(t) :: x
  x = t(s)
  print *, allocated(x%c)
end program
