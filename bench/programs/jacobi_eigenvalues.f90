! Eigenvalues of a symmetric matrix by cyclic Jacobi rotations
program jacobi_eigenvalues
  implicit none
  integer, parameter :: dp = kind(1.0d0), n = 240
  real(dp) :: a(n, n), theta, t, c, s, x, y, off, trace
  integer :: i, j, k, sweep
  do j = 1, n
    do i = 1, n
      a(i, j) = 1.0_dp/(i + j - 1) + 0.1_dp*cos(1.0_dp*abs(i - j))
    end do
    a(j, j) = a(j, j) + 0.02_dp*j
  end do
  do sweep = 1, 12
    off = 0
    do j = 2, n
      do i = 1, j - 1
        off = off + a(i, j)**2
      end do
    end do
    if (off < 1.0e-22_dp) exit
    do i = 1, n - 1
      do j = i + 1, n
        if (abs(a(i, j)) < 1.0e-14_dp) cycle
        theta = 0.5_dp*(a(j, j) - a(i, i))/a(i, j)
        t = sign(1.0_dp, theta)/(abs(theta) + sqrt(theta**2 + 1.0_dp))
        c = 1.0_dp/sqrt(t**2 + 1.0_dp)
        s = t*c
        do k = 1, n
          x = a(k, i)
          y = a(k, j)
          a(k, i) = c*x - s*y
          a(k, j) = s*x + c*y
        end do
        do k = 1, n
          x = a(i, k)
          y = a(j, k)
          a(i, k) = c*x - s*y
          a(j, k) = s*x + c*y
        end do
      end do
    end do
  end do
  trace = 0
  do i = 1, n
    trace = trace + a(i, i)
  end do
  x = -huge(x)
  y = huge(y)
  do i = 1, n
    x = max(x, a(i, i))
    y = min(y, a(i, i))
  end do
  print '(3es20.9)', trace, x, y
end program jacobi_eigenvalues
