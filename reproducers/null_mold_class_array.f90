program p
  implicit none
  class(*), pointer :: q(:)
  nullify (q)
  call s(null(q))
contains
  subroutine s(a)
    class(*), pointer :: a(:)
    print *, associated(a)
  end subroutine
end program
