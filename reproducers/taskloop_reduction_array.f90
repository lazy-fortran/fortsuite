program p
  implicit none
  complex, allocatable :: a(:)
  integer :: k
  allocate (a(2))
  a = 1
  !$omp parallel
  !$omp single
  !$omp taskloop reduction(*:a)
  do k = 1, 4
    a = a*2
  end do
  !$omp end single
  !$omp end parallel
  print *, real(a)
end program
