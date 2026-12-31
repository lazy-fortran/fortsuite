module m
  type t
    integer :: i = 0
  contains
    final :: f
  end type
  integer :: n = 0
contains
  subroutine f(x)
    type(t), intent(inout) :: x
    !$omp atomic
    n = n + 1
  end subroutine
end module
program p
  use m
  call s()
  print *, n
contains
  subroutine s()
    type(t) :: v
    !$omp parallel private(v) num_threads(4)
    v%i = 1
    !$omp end parallel
  end subroutine
end program
