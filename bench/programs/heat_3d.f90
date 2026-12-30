! Heat conduction in a box with a material that varies, seven points, whole arrays and loops
program heat_3d
  implicit none
  integer, parameter :: dp = kind(1.0d0), n = 64, steps = 150
  real(dp), allocatable :: t(:, :, :), new(:, :, :), k(:, :, :)
  real(dp) :: flux, dt
  integer :: i, j, l, step
  allocate (t(n, n, n), new(n, n, n), k(n, n, n))
  do l = 1, n
    do j = 1, n
      do i = 1, n
        k(i, j, l) = 1.0_dp + 0.5_dp*sin(0.2_dp*i)*cos(0.1_dp*(j + l))
        t(i, j, l) = merge(1.0_dp, 0.0_dp, (i - n/2)**2 + (j - n/2)**2 + (l - n/2)**2 < 100)
      end do
    end do
  end do
  dt = 0.1_dp
  new = t
  do step = 1, steps
    do l = 2, n - 1
      do j = 2, n - 1
        do i = 2, n - 1
          flux = (k(i + 1, j, l) + k(i, j, l))*(t(i + 1, j, l) - t(i, j, l)) &
               - (k(i, j, l) + k(i - 1, j, l))*(t(i, j, l) - t(i - 1, j, l)) &
               + (k(i, j + 1, l) + k(i, j, l))*(t(i, j + 1, l) - t(i, j, l)) &
               - (k(i, j, l) + k(i, j - 1, l))*(t(i, j, l) - t(i, j - 1, l)) &
               + (k(i, j, l + 1) + k(i, j, l))*(t(i, j, l + 1) - t(i, j, l)) &
               - (k(i, j, l) + k(i, j, l - 1))*(t(i, j, l) - t(i, j, l - 1))
          new(i, j, l) = t(i, j, l) + 0.5_dp*dt*flux
        end do
      end do
    end do
    t = new
    t(1, :, :) = t(2, :, :)
    t(n, :, :) = t(n - 1, :, :)
    t(:, 1, :) = t(:, 2, :)
    t(:, n, :) = t(:, n - 1, :)
    t(:, :, 1) = t(:, :, 2)
    t(:, :, n) = t(:, :, n - 1)
  end do
  print '(3es20.10)', maxval(t), sum(t)/n**3, t(n/2, n/2, n/4)
end program heat_3d
