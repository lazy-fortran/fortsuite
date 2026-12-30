! Linear systems by elimination with row pivots, with sections of arrays, and the inverse
module elimination
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  subroutine factorize(a, pivot)
    real(dp), intent(inout) :: a(:, :)
    integer, intent(out) :: pivot(:)
    real(dp) :: row(size(a, 2))
    integer :: k, j, n, best
    n = size(a, 1)
    do k = 1, n
      best = k - 1 + maxloc(abs(a(k:n, k)), 1)
      pivot(k) = best
      if (best /= k) then
        row = a(k, :)
        a(k, :) = a(best, :)
        a(best, :) = row
      end if
      a(k + 1:n, k) = a(k + 1:n, k)/a(k, k)
      do j = k + 1, n
        a(k + 1:n, j) = a(k + 1:n, j) - a(k + 1:n, k)*a(k, j)
      end do
    end do
  end subroutine factorize

  subroutine substitute(a, pivot, x)
    real(dp), intent(in) :: a(:, :)
    integer, intent(in) :: pivot(:)
    real(dp), intent(inout) :: x(:)
    real(dp) :: t
    integer :: k, n
    n = size(x)
    do k = 1, n
      t = x(pivot(k))
      x(pivot(k)) = x(k)
      x(k) = t
    end do
    do k = 1, n
      x(k + 1:n) = x(k + 1:n) - x(k)*a(k + 1:n, k)
    end do
    do k = n, 1, -1
      x(k) = x(k)/a(k, k)
      x(1:k - 1) = x(1:k - 1) - x(k)*a(1:k - 1, k)
    end do
  end subroutine substitute
end module elimination

program lu_pivots
  use elimination
  implicit none
  integer, parameter :: n = 140
  real(dp) :: a(n, n), lu(n, n), inverse(n, n), error, trace
  integer :: pivot(n), i, j, r
  error = 0
  trace = 0
  do r = 1, 40
    do j = 1, n
      do i = 1, n
        a(i, j) = sin(real(i*j + r, dp)) + merge(2.0_dp, 0.0_dp, i == j)
      end do
    end do
    lu = a
    call factorize(lu, pivot)
    inverse = 0
    do j = 1, n
      inverse(j, j) = 1
      call substitute(lu, pivot, inverse(:, j))
    end do
    do i = 1, n
      trace = trace + inverse(i, i)
    end do
    error = max(error, abs(dot_product(a(3, :), inverse(:, 3)) - 1))
  end do
  print '(es18.8, l3)', trace, error < 1.0e-9_dp
end program lu_pivots
