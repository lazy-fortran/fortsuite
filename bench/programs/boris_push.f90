! Charged particles in a magnetic mirror with the Boris scheme, arrays of particles
module boris
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  subroutine push(x, v, dt)
    real(dp), intent(inout), contiguous :: x(:, :), v(:, :)
    real(dp), intent(in) :: dt
    real(dp) :: bx, by, bz, tx, ty, tz, s, ux, uy, uz
    integer :: i
    do i = 1, size(x, 1)
      bx = -0.1_dp*x(i, 1)*x(i, 3)
      by = -0.1_dp*x(i, 2)*x(i, 3)
      bz = 1.0_dp + 0.1_dp*x(i, 3)**2
      tx = 0.5_dp*dt*bx
      ty = 0.5_dp*dt*by
      tz = 0.5_dp*dt*bz
      s = 2.0_dp/(1.0_dp + tx*tx + ty*ty + tz*tz)
      ux = v(i, 1) + v(i, 2)*tz - v(i, 3)*ty
      uy = v(i, 2) + v(i, 3)*tx - v(i, 1)*tz
      uz = v(i, 3) + v(i, 1)*ty - v(i, 2)*tx
      v(i, 1) = v(i, 1) + s*(uy*tz - uz*ty)
      v(i, 2) = v(i, 2) + s*(uz*tx - ux*tz)
      v(i, 3) = v(i, 3) + s*(ux*ty - uy*tx)
      x(i, 1) = x(i, 1) + dt*v(i, 1)
      x(i, 2) = x(i, 2) + dt*v(i, 2)
      x(i, 3) = x(i, 3) + dt*v(i, 3)
    end do
  end subroutine push
end module boris

program boris_push
  use boris
  implicit none
  integer, parameter :: n = 2000, steps = 12000
  real(dp), allocatable :: x(:, :), v(:, :)
  integer :: i, k
  allocate (x(n, 3), v(n, 3))
  do i = 1, n
    x(i, :) = [0.1_dp*cos(1.0_dp*i), 0.1_dp*sin(1.0_dp*i), 0.0_dp]
    v(i, :) = [0.3_dp*sin(2.0_dp*i), 0.3_dp*cos(2.0_dp*i), 0.1_dp + 0.0001_dp*i]
  end do
  do k = 1, steps
    call push(x, v, 0.02_dp)
  end do
  print '(4es22.12)', sum(v**2)/n, sum(abs(x(:, 3)))/n, maxval(x(:, 1)), minval(x(:, 2))
end program boris_push
