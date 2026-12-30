! Bounce averages over trapped orbits: Gauss-Legendre rules, elliptic integrals, roots by bisection and Newton steps
module averages
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp), parameter :: pi = acos(-1.0_dp)
contains
  pure subroutine gauss(x, w)
    real(dp), intent(out) :: x(:), w(:)
    real(dp) :: z, p0, p1, p2, dp1
    integer :: i, j, k, n
    n = size(x)
    do i = 1, n
      z = cos(pi*(i - 0.25_dp)/(n + 0.5_dp))
      do k = 1, 8
        p1 = 1
        p2 = 0
        do j = 1, n
          p0 = p2
          p2 = p1
          p1 = ((2*j - 1)*z*p2 - (j - 1)*p0)/j
        end do
        dp1 = n*(z*p1 - p2)/(z*z - 1.0_dp)
        z = z - p1/dp1
      end do
      x(i) = z
      w(i) = 2.0_dp/((1.0_dp - z*z)*dp1*dp1)
    end do
  end subroutine gauss

  pure real(dp) function field(theta, eps)
    real(dp), intent(in) :: theta, eps
    field = 1.0_dp/(1.0_dp + eps*cos(theta) + 0.1_dp*eps*cos(3.0_dp*theta))
  end function field

  pure real(dp) function turning_point(level, eps)
    real(dp), intent(in) :: level, eps
    real(dp) :: low, high, middle
    integer :: i
    low = 0
    high = pi
    do i = 1, 45
      middle = 0.5_dp*(low + high)
      if (field(middle, eps) < level) then
        low = middle
      else
        high = middle
      end if
    end do
    turning_point = 0.5_dp*(low + high)
  end function turning_point

  elemental real(dp) function elliptic_k(m)          ! by the arithmetic-geometric mean
    real(dp), intent(in) :: m
    real(dp) :: a, b, t
    a = 1
    b = sqrt(1.0_dp - m)
    do while (abs(a - b) > 1.0e-14_dp*a)
      t = 0.5_dp*(a + b)
      b = sqrt(a*b)
      a = t
    end do
    elliptic_k = 0.5_dp*pi/a
  end function elliptic_k
end module averages

program bounce_average
  use averages
  implicit none
  integer, parameter :: n = 48, surfaces = 120, levels = 200
  real(dp) :: x(n), w(n), eps, level, theta, s, period, total, low, high
  integer :: i, j, k
  call gauss(x, w)
  total = 0
  do i = 1, surfaces
    eps = 0.3_dp*i/surfaces
    low = field(0.0_dp, eps)
    high = field(pi, eps)
    do j = 1, levels
      level = low + (high - low)*j/(levels + 1.0_dp)
      theta = turning_point(level, eps)
      period = 0
      do k = 1, n
        s = theta*sin(0.5_dp*pi*x(k))
        period = period + w(k)*0.5_dp*pi*theta*cos(0.5_dp*pi*x(k))/sqrt(max(level - field(s, eps), 1.0e-12_dp))
      end do
      total = total + period*elliptic_k(real(j, dp)/(levels + 1))
    end do
  end do
  print '(2es18.7)', total/(surfaces*levels), sum(w)
end program bounce_average
