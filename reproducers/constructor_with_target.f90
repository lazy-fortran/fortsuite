program p
  type t
    integer, pointer :: i
  end type
  integer, target, save :: k = 7
  type(t) :: x = t(k)
  print *, x%i
end program
