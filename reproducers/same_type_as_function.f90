program p
  implicit none
  type t
    integer :: i
  end type
  type(t) :: x
  print *, same_type_as(f(), x)
contains
  function f()
    class(*), pointer :: f
    allocate (t :: f)
  end function
end program
