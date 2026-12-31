program p
  implicit none
  type t
    character(:), pointer :: c(:,:)
  end type
  type(t) :: x
  x%c => f()
  print *, len(x%c), shape(x%c)
contains
  function f() result(r)
    character(:), pointer :: r(:,:)
    allocate (character(3) :: r(2,2))
  end function
end program
