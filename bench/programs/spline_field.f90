! Tricubic interpolation from precomputed coefficients with derivatives, as for magnetic fields on a grid
module splines
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: spline_t
    integer :: n(3)
    real(dp) :: h(3)
    real(dp), allocatable :: c(:, :, :, :, :, :)
  end type spline_t
contains
  subroutine second_derivatives(y, h, m)             ! natural cubic spline
    real(dp), intent(in) :: y(:), h
    real(dp), intent(out) :: m(:)
    real(dp) :: u(size(y)), p
    integer :: i, n
    n = size(y)
    m(1) = 0
    u(1) = 0
    do i = 2, n - 1
      p = 0.5_dp*m(i - 1) + 2.0_dp
      m(i) = -0.5_dp/p
      u(i) = (3.0_dp*(y(i + 1) - 2.0_dp*y(i) + y(i - 1))/h**2 - 0.5_dp*u(i - 1))/p
    end do
    m(n) = 0
    do i = n - 1, 1, -1
      m(i) = m(i)*m(i + 1) + u(i)
    end do
  end subroutine second_derivatives

  subroutine coefficients(y, h, c)                   ! c(power, interval)
    real(dp), intent(in) :: y(:), h
    real(dp), intent(out) :: c(0:, :)
    real(dp) :: m(size(y))
    integer :: i
    call second_derivatives(y, h, m)
    do i = 1, size(y) - 1
      c(0, i) = y(i)
      c(1, i) = (y(i + 1) - y(i))/h - h*(2.0_dp*m(i) + m(i + 1))/6.0_dp
      c(2, i) = 0.5_dp*m(i)
      c(3, i) = (m(i + 1) - m(i))/(6.0_dp*h)
    end do
  end subroutine coefficients

  subroutine build(s, values, h)
    type(spline_t), intent(out) :: s
    real(dp), intent(in) :: values(:, :, :), h(3)
    real(dp), allocatable :: a(:, :, :, :), b(:, :, :, :, :)
    real(dp) :: line(0:3, max(size(values, 1), size(values, 2), size(values, 3)))
    integer :: i, j, k, p, q, n1, n2, n3
    n1 = size(values, 1)
    n2 = size(values, 2)
    n3 = size(values, 3)
    s%n = [n1, n2, n3] - 1
    s%h = h
    allocate (a(0:3, n1, n2, n3), b(0:3, 0:3, n1, n2, n3), s%c(0:3, 0:3, 0:3, n1, n2, n3))
    a = 0
    b = 0
    s%c = 0
    do k = 1, n3
      do j = 1, n2
        call coefficients(values(:, j, k), h(1), line(:, :n1))
        a(:, :n1 - 1, j, k) = line(:, :n1 - 1)
      end do
    end do
    do k = 1, n3
      do i = 1, n1 - 1
        do p = 0, 3
          call coefficients(a(p, i, :, k), h(2), line(:, :n2))
          b(p, :, i, :n2 - 1, k) = line(:, :n2 - 1)
        end do
      end do
    end do
    do j = 1, n2 - 1
      do i = 1, n1 - 1
        do q = 0, 3
          do p = 0, 3
            call coefficients(b(p, q, i, j, :), h(3), line(:, :n3))
            s%c(p, q, :, i, j, :n3 - 1) = line(:, :n3 - 1)
          end do
        end do
      end do
    end do
  end subroutine build

  subroutine evaluate(s, x, y, dy)
    type(spline_t), intent(in) :: s
    real(dp), intent(in) :: x(3)
    real(dp), intent(out) :: y, dy(3)
    real(dp) :: t(3), u(0:3, 0:3), du(0:3, 0:3), v(0:3), dv1(0:3), dv2(0:3)
    integer :: i(3), p, q
    i = min(max(int(x/s%h), 0), s%n - 1)
    t = x - i*s%h
    i = i + 1
    do q = 0, 3
      do p = 0, 3
        associate (c => s%c(:, p, q, i(1), i(2), i(3)))
          u(p, q) = c(1) + t(1)*(c(2) + t(1)*(c(3) + t(1)*c(4)))
          du(p, q) = c(2) + t(1)*(2.0_dp*c(3) + t(1)*3.0_dp*c(4))
        end associate
      end do
    end do
    do q = 0, 3
      v(q) = u(0, q) + t(2)*(u(1, q) + t(2)*(u(2, q) + t(2)*u(3, q)))
      dv1(q) = du(0, q) + t(2)*(du(1, q) + t(2)*(du(2, q) + t(2)*du(3, q)))
      dv2(q) = u(1, q) + t(2)*(2.0_dp*u(2, q) + t(2)*3.0_dp*u(3, q))
    end do
    y = v(0) + t(3)*(v(1) + t(3)*(v(2) + t(3)*v(3)))
    dy(1) = dv1(0) + t(3)*(dv1(1) + t(3)*(dv1(2) + t(3)*dv1(3)))
    dy(2) = dv2(0) + t(3)*(dv2(1) + t(3)*(dv2(2) + t(3)*dv2(3)))
    dy(3) = v(1) + t(3)*(2.0_dp*v(2) + t(3)*3.0_dp*v(3))
  end subroutine evaluate
end module splines

program spline_field
  use splines
  implicit none
  integer, parameter :: n = 24, points = 1000000
  type(spline_t) :: s
  real(dp) :: values(n, n, n), h(3), x(3), y, dy(3), total(4)
  integer :: i, j, k
  h = 1.0_dp/(n - 1)
  do k = 1, n
    do j = 1, n
      do i = 1, n
        values(i, j, k) = sin(3.0_dp*(i - 1)*h(1))*cos(2.0_dp*(j - 1)*h(2)) + ((k - 1)*h(3))**2
      end do
    end do
  end do
  call build(s, values, h)
  total = 0
  x = [0.1_dp, 0.2_dp, 0.3_dp]
  do i = 1, points
    x = x + [0.6180339887_dp, 0.7548776662_dp, 0.5698402910_dp]
    x = x - int(x)
    call evaluate(s, x, y, dy)
    total = total + [y, dy]
  end do
  print '(4es22.12)', total/points
end program spline_field
