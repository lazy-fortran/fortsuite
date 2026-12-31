program p
  implicit none
  call s(null(), k=1)
contains
  subroutine s(a, k)
    integer, allocatable, optional :: a(:)
    integer :: k
    print *, present(a), k
  end subroutine
end program
