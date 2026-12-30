! Least squares by Householder reflections
program qr_least_squares
  implicit none
  integer, parameter :: dp = kind(1.0d0), m = 400, n = 120
  real(dp), allocatable :: a(:, :), b(:)
  real(dp) :: v(m), x(n), alpha, beta, t
  integer :: i, j, k, r
  real(dp) :: total
  allocate (a(m, n), b(m))
  total = 0
  do r = 1, 14
    do j = 1, n
      do i = 1, m
        t = -1.0_dp + 2.0_dp*(i - 1)/(m - 1)
        a(i, j) = cos((j - 1)*acos(t)) + 1.0e-3_dp*mod(i*j + r, 7)
      end do
    end do
    do i = 1, m
      t = -1.0_dp + 2.0_dp*(i - 1)/(m - 1)
      b(i) = exp(t)*sin(5.0_dp*t)
    end do
    do k = 1, n
      alpha = -sign(norm2(a(k:, k)), a(k, k))
      v(k:) = a(k:, k)
      v(k) = v(k) - alpha
      beta = 2.0_dp/dot_product(v(k:), v(k:))
      do j = k, n
        t = beta*dot_product(v(k:), a(k:, j))
        a(k:, j) = a(k:, j) - t*v(k:)
      end do
      t = beta*dot_product(v(k:), b(k:))
      b(k:) = b(k:) - t*v(k:)
    end do
    do k = n, 1, -1
      x(k) = (b(k) - dot_product(a(k, k + 1:), x(k + 1:)))/a(k, k)
    end do
    total = total + norm2(b(n + 1:)) + x(2)
  end do
  print '(3es20.8)', total, x(2), x(3)
end program qr_least_squares
