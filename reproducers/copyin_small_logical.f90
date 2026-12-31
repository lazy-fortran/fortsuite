program p
  implicit none
  logical(1) :: a = .true.
  logical(2) :: b = .true.
  !$omp threadprivate(a, b)
  !$omp parallel copyin(a, b) num_threads(1)
  print *, a, b
  !$omp end parallel
end program
