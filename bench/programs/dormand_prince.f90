! Adaptive Dormand-Prince integration with a procedure argument: three bodies and a stiff-ish oscillator
module integrator
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  abstract interface
    subroutine rate(t, y, dy)
      import :: dp
      real(dp), intent(in) :: t, y(:)
      real(dp), intent(out) :: dy(:)
    end subroutine rate
  end interface
  real(dp), parameter :: c(7) = [0.0_dp, 0.2_dp, 0.3_dp, 0.8_dp, 8.0_dp/9.0_dp, 1.0_dp, 1.0_dp]
  real(dp), parameter :: a(6, 7) = reshape([ &
    0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, &
    0.2_dp, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, &
    3.0_dp/40.0_dp, 9.0_dp/40.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, &
    44.0_dp/45.0_dp, -56.0_dp/15.0_dp, 32.0_dp/9.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, &
    19372.0_dp/6561.0_dp, -25360.0_dp/2187.0_dp, 64448.0_dp/6561.0_dp, -212.0_dp/729.0_dp, 0.0_dp, 0.0_dp, &
    9017.0_dp/3168.0_dp, -355.0_dp/33.0_dp, 46732.0_dp/5247.0_dp, 49.0_dp/176.0_dp, -5103.0_dp/18656.0_dp, 0.0_dp, &
    35.0_dp/384.0_dp, 0.0_dp, 500.0_dp/1113.0_dp, 125.0_dp/192.0_dp, -2187.0_dp/6784.0_dp, 11.0_dp/84.0_dp], [6, 7])
  real(dp), parameter :: e(7) = [71.0_dp/57600.0_dp, 0.0_dp, -71.0_dp/16695.0_dp, 71.0_dp/1920.0_dp, &
                                 -17253.0_dp/339200.0_dp, 22.0_dp/525.0_dp, -1.0_dp/40.0_dp]
contains
  subroutine integrate(f, y, from, to, tolerance, steps)
    procedure(rate) :: f
    real(dp), intent(inout) :: y(:)
    real(dp), intent(in) :: from, to, tolerance
    integer, intent(out) :: steps
    real(dp) :: k(size(y), 7), z(size(y)), t, h, error
    integer :: s, j
    t = from
    h = 1.0e-3_dp*(to - from)
    steps = 0
    call f(t, y, k(:, 1))
    do while (t < to)
      h = min(h, to - t)
      do s = 2, 7
        z = y
        do j = 1, s - 1
          z = z + h*a(j, s)*k(:, j)
        end do
        call f(t + c(s)*h, z, k(:, s))
      end do
      error = h*maxval(abs(matmul(k, e)))/tolerance
      if (error <= 1.0_dp) then
        t = t + h
        y = z
        k(:, 1) = k(:, 7)
        steps = steps + 1
      end if
      h = h*min(5.0_dp, max(0.2_dp, 0.9_dp*max(error, 1.0e-10_dp)**(-0.2_dp)))
    end do
  end subroutine integrate
end module integrator

module bodies
  use integrator, only: dp
  implicit none
  real(dp), parameter :: mass(3) = [1.0_dp, 1.0e-3_dp, 3.0e-4_dp]
contains
  subroutine gravity(t, y, dy)
    real(dp), intent(in) :: t, y(:)
    real(dp), intent(out) :: dy(:)
    real(dp) :: d(2), r3
    integer :: i, j
    dy(:6) = y(7:12)
    dy(7:12) = 0*t
    do i = 1, 3
      do j = 1, 3
        if (i == j) cycle
        d = y(2*j - 1:2*j) - y(2*i - 1:2*i)
        r3 = (d(1)**2 + d(2)**2)*sqrt(d(1)**2 + d(2)**2)
        dy(2*i + 5:2*i + 6) = dy(2*i + 5:2*i + 6) + mass(j)*d/r3
      end do
    end do
  end subroutine gravity

  subroutine oscillator(t, y, dy)
    real(dp), intent(in) :: t, y(:)
    real(dp), intent(out) :: dy(:)
    dy(1) = y(2)
    dy(2) = 20.0_dp*(1.0_dp - y(1)**2)*y(2) - y(1) + 0.1_dp*cos(t)
  end subroutine oscillator
end module bodies

program dormand_prince
  use integrator
  use bodies
  implicit none
  real(dp) :: y(12), x(2)
  integer :: steps, more, r
  do r = 1, 8
    y = [0.0_dp, 0.0_dp, 1.0_dp, 0.0_dp, 0.0_dp, 1.9_dp, 0.0_dp, 0.0_dp, 0.0_dp, 1.0_dp, -0.7_dp, 0.0_dp]
    call integrate(gravity, y, 0.0_dp, 300.0_dp + r, 1.0e-9_dp, steps)
    x = [2.0_dp, 0.0_dp]
    call integrate(oscillator, x, 0.0_dp, 400.0_dp + r, 1.0e-8_dp, more)
  end do
  print '(3es14.3)', y(3:4), x(1)
  print '(a, l2)', 'steps', steps > 1000 .and. more > 1000
end program dormand_prince
