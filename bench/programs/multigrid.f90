! Poisson equation on a square with V cycles, recursive
module levels
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  subroutine smooth(u, f, h, rounds)                 ! red and black points
    real(dp), intent(inout) :: u(0:, 0:)
    real(dp), intent(in) :: f(0:, 0:), h
    integer, intent(in) :: rounds
    integer :: i, j, k, colour, n
    n = ubound(u, 1)
    do k = 1, rounds
      do colour = 0, 1
        do j = 1, n - 1
          do i = 1 + mod(j + colour, 2), n - 1, 2
            u(i, j) = 0.25_dp*(u(i - 1, j) + u(i + 1, j) + u(i, j - 1) + u(i, j + 1) + h*h*f(i, j))
          end do
        end do
      end do
    end do
  end subroutine smooth

  recursive subroutine cycle_v(u, f, h)
    real(dp), intent(inout) :: u(0:, 0:)
    real(dp), intent(in) :: f(0:, 0:), h
    real(dp), allocatable :: r(:, :), e(:, :), g(:, :)
    integer :: i, j, n
    n = ubound(u, 1)
    if (n <= 2) then
      call smooth(u, f, h, 4)
      return
    end if
    call smooth(u, f, h, 2)
    allocate (r(0:n, 0:n), e(0:n/2, 0:n/2), g(0:n/2, 0:n/2))
    r = 0
    do j = 1, n - 1
      do i = 1, n - 1
        r(i, j) = f(i, j) + (u(i - 1, j) + u(i + 1, j) + u(i, j - 1) + u(i, j + 1) - 4.0_dp*u(i, j))/h**2
      end do
    end do
    g = 0
    e = 0
    do j = 1, n/2 - 1
      do i = 1, n/2 - 1
        g(i, j) = 0.25_dp*r(2*i, 2*j) + 0.125_dp*(r(2*i - 1, 2*j) + r(2*i + 1, 2*j) + r(2*i, 2*j - 1) + r(2*i, 2*j + 1)) &
                  + 0.0625_dp*(r(2*i - 1, 2*j - 1) + r(2*i + 1, 2*j - 1) + r(2*i - 1, 2*j + 1) + r(2*i + 1, 2*j + 1))
      end do
    end do
    call cycle_v(e, g, 2.0_dp*h)
    do j = 0, n/2 - 1
      do i = 0, n/2 - 1
        u(2*i, 2*j) = u(2*i, 2*j) + e(i, j)
        u(2*i + 1, 2*j) = u(2*i + 1, 2*j) + 0.5_dp*(e(i, j) + e(i + 1, j))
        u(2*i, 2*j + 1) = u(2*i, 2*j + 1) + 0.5_dp*(e(i, j) + e(i, j + 1))
        u(2*i + 1, 2*j + 1) = u(2*i + 1, 2*j + 1) + 0.25_dp*(e(i, j) + e(i + 1, j) + e(i, j + 1) + e(i + 1, j + 1))
      end do
    end do
    call smooth(u, f, h, 2)
  end subroutine cycle_v
end module levels

program multigrid
  use levels
  implicit none
  integer, parameter :: n = 512
  real(dp), allocatable :: u(:, :), f(:, :)
  real(dp) :: h, x, y
  integer :: i, j, k
  allocate (u(0:n, 0:n), f(0:n, 0:n))
  h = 1.0_dp/n
  do j = 0, n
    y = j*h
    do i = 0, n
      x = i*h
      f(i, j) = 2.0_dp*(x*(1.0_dp - x) + y*(1.0_dp - y))
    end do
  end do
  u = 0
  do k = 1, 24
    call cycle_v(u, f, h)
  end do
  print '(2es20.10)', u(n/2, n/2), sum(u)*h*h
end program multigrid
