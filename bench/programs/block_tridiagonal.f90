! Block-tridiagonal system by block elimination with pivoting inside the blocks
module blocks
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  subroutine factorize(a, pivot)
    real(dp), intent(inout) :: a(:, :)
    integer, intent(out) :: pivot(:)
    real(dp) :: row(size(a, 2)), factor
    integer :: i, j, k, n
    n = size(a, 1)
    do k = 1, n
      pivot(k) = k - 1 + maxloc(abs(a(k:, k)), 1)
      if (pivot(k) /= k) then
        row = a(k, :)
        a(k, :) = a(pivot(k), :)
        a(pivot(k), :) = row
      end if
      a(k + 1:, k) = a(k + 1:, k)/a(k, k)
      do j = k + 1, n
        factor = a(k, j)
        do i = k + 1, n
          a(i, j) = a(i, j) - a(i, k)*factor
        end do
      end do
    end do
  end subroutine factorize

  subroutine solve(a, pivot, b)
    real(dp), intent(in) :: a(:, :)
    integer, intent(in) :: pivot(:)
    real(dp), intent(inout) :: b(:, :)
    real(dp) :: t
    integer :: i, j, k, n
    n = size(a, 1)
    do j = 1, size(b, 2)
      do k = 1, n
        t = b(pivot(k), j)
        b(pivot(k), j) = b(k, j)
        b(k, j) = t
        do i = k + 1, n
          b(i, j) = b(i, j) - a(i, k)*t
        end do
      end do
      do k = n, 1, -1
        b(k, j) = b(k, j)/a(k, k)
        t = b(k, j)
        do i = 1, k - 1
          b(i, j) = b(i, j) - a(i, k)*t
        end do
      end do
    end do
  end subroutine solve
end module blocks

program block_tridiagonal
  use blocks
  implicit none
  integer, parameter :: m = 20, n = 300, rounds = 14
  real(dp), allocatable :: d(:, :, :), u(:, :, :), l(:, :, :), x(:, :, :)
  integer :: pivot(m), i, j, k, r
  real(dp) :: total
  allocate (d(m, m, n), u(m, m, n), l(m, m, n), x(m, 1, n))
  total = 0
  do r = 1, rounds
    do k = 1, n
      do j = 1, m
        do i = 1, m
          d(i, j, k) = 1.0_dp/(1 + abs(i - j) + mod(k, 5))
          u(i, j, k) = 0.05_dp*cos(1.0_dp*(i + 2*j + k))
          l(i, j, k) = 0.05_dp*sin(1.0_dp*(2*i + j - k + r))
        end do
        d(j, j, k) = d(j, j, k) + 3
        x(j, 1, k) = j + 0.01_dp*k
      end do
    end do
    do k = 1, n
      if (k > 1) then
        d(:, :, k) = d(:, :, k) - matmul(l(:, :, k), u(:, :, k - 1))
        x(:, :, k) = x(:, :, k) - matmul(l(:, :, k), x(:, :, k - 1))
      end if
      call factorize(d(:, :, k), pivot)
      call solve(d(:, :, k), pivot, u(:, :, k))
      call solve(d(:, :, k), pivot, x(:, :, k))
    end do
    do k = n - 1, 1, -1
      x(:, :, k) = x(:, :, k) - matmul(u(:, :, k), x(:, :, k + 1))
    end do
    total = total + sum(x)
  end do
  print '(3es22.12)', total, x(1, 1, 1), x(m, 1, n)
end program block_tridiagonal
