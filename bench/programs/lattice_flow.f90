! Lattice Boltzmann flow with nine velocities in a channel with an obstacle
program lattice_flow
  implicit none
  integer, parameter :: dp = kind(1.0d0), nx = 160, ny = 60, steps = 300
  integer, parameter :: ex(0:8) = [0, 1, 0, -1, 0, 1, -1, -1, 1], ey(0:8) = [0, 0, 1, 0, -1, 1, 1, -1, -1]
  integer, parameter :: opposite(0:8) = [0, 3, 4, 1, 2, 7, 8, 5, 6]
  real(dp), parameter :: w(0:8) = [4.0_dp/9.0_dp, 1.0_dp/9.0_dp, 1.0_dp/9.0_dp, 1.0_dp/9.0_dp, 1.0_dp/9.0_dp, &
                                   1.0_dp/36.0_dp, 1.0_dp/36.0_dp, 1.0_dp/36.0_dp, 1.0_dp/36.0_dp]
  real(dp), parameter :: vx(0:8) = real(ex, dp), vy(0:8) = real(ey, dp)
  real(dp), parameter :: omega = 1.4_dp, force = 1.0e-5_dp
  real(dp), allocatable :: f(:, :, :), g(:, :, :)
  logical, allocatable :: solid(:, :)
  real(dp) :: rho, ux, uy, u2, eu, total
  integer :: i, j, k, step, ii, jj
  allocate (f(0:8, nx, ny), g(0:8, nx, ny), solid(nx, ny))
  do j = 1, ny
    do i = 1, nx
      solid(i, j) = j == 1 .or. j == ny .or. (i - 40)**2 + (j - 30)**2 < 64
      f(:, i, j) = w
    end do
  end do
  do step = 1, steps
    do j = 1, ny
      do i = 1, nx
        if (solid(i, j)) then
          g(:, i, j) = f(opposite, i, j)
          cycle
        end if
        rho = sum(f(:, i, j))
        ux = dot_product(vx, f(:, i, j))/rho
        uy = dot_product(vy, f(:, i, j))/rho
        u2 = ux*ux + uy*uy
        do k = 0, 8
          eu = ex(k)*ux + ey(k)*uy
          g(k, i, j) = f(k, i, j) + 3.0_dp*w(k)*ex(k)*force &
                       + omega*(w(k)*rho*(1.0_dp + 3.0_dp*eu + 4.5_dp*eu*eu - 1.5_dp*u2) - f(k, i, j))
        end do
      end do
    end do
    do j = 1, ny
      do i = 1, nx
        do k = 0, 8
          ii = modulo(i - 1 + ex(k), nx) + 1
          jj = modulo(j - 1 + ey(k), ny) + 1
          f(k, ii, jj) = g(k, i, j)
        end do
      end do
    end do
  end do
  total = 0
  do j = 1, ny
    do i = 1, nx
      if (.not. solid(i, j)) total = total + dot_product(vx, f(:, i, j))
    end do
  end do
  print '(2es20.9)', total/(nx*ny), sum(f)
end program lattice_flow
