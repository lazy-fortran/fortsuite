program p
  procedure(integer), pointer :: f
  integer :: k
  f => g
  k = 0
  !$omp parallel default(none) num_threads(1) shared(k)
  k = f()
  !$omp end parallel
  print *, k
contains
  integer function g()
    g = 3
  end function
end program
