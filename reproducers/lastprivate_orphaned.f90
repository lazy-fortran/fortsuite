program p
  call s()
contains
  subroutine s()
    integer :: i, k
    !$omp do lastprivate(k)
    do i = 1, 3
      k = i
    end do
    print *, k
  end subroutine
end program
