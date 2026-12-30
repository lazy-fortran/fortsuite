! Guiding centres in an analytic tokamak field, fourth-order Runge-Kutta
module tokamak_field
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp), parameter :: r0 = 1.65_dp, b0 = 2.0_dp, q0 = 1.1_dp, q1 = 1.9_dp
  type :: field_t
    real(dp) :: b, db_dr, db_dtheta, q
  end type field_t
contains
  pure subroutine evaluate(r, theta, f)
    real(dp), intent(in) :: r, theta
    type(field_t), intent(out) :: f
    real(dp) :: h
    h = 1.0_dp + r/r0*cos(theta)
    f%b = b0/h
    f%db_dr = -b0/h**2*cos(theta)/r0
    f%db_dtheta = b0/h**2*r/r0*sin(theta)
    f%q = q0 + q1*r**2
  end subroutine evaluate

  pure subroutine velocity(z, mu, dz)
    real(dp), intent(in) :: z(4), mu
    real(dp), intent(out) :: dz(4)
    type(field_t) :: f
    real(dp) :: drift, transit
    call evaluate(z(1), z(2), f)
    drift = (mu*f%b + z(4)**2)/(f%b*b0)
    transit = z(4)/(f%q*r0)
    dz(1) = -drift*f%db_dtheta/(z(1)*f%b)
    dz(2) = transit + drift*f%db_dr/(z(1)*f%b)
    dz(3) = z(4)/r0
    dz(4) = -mu*f%db_dtheta/(f%q*r0)
  end subroutine velocity
end module tokamak_field

program guiding_center
  use tokamak_field
  implicit none
  integer, parameter :: particles = 60, steps = 6000
  real(dp) :: z(4), k1(4), k2(4), k3(4), k4(4), dt, mu, mean(4), widest, r_low, r_high
  integer :: p, n
  dt = 0.05_dp
  mean = 0
  widest = 0
  do p = 1, particles
    z = [0.2_dp + 0.004_dp*p, 0.1_dp*p, 0.0_dp, 0.05_dp + 0.01_dp*mod(p, 13)]
    mu = 0.002_dp*(1 + mod(p, 7))
    r_low = z(1)
    r_high = z(1)
    do n = 1, steps
      call velocity(z, mu, k1)
      call velocity(z + 0.5_dp*dt*k1, mu, k2)
      call velocity(z + 0.5_dp*dt*k2, mu, k3)
      call velocity(z + dt*k3, mu, k4)
      z = z + dt/6.0_dp*(k1 + 2.0_dp*k2 + 2.0_dp*k3 + k4)
      r_low = min(r_low, z(1))
      r_high = max(r_high, z(1))
    end do
    mean = mean + z/particles
    widest = max(widest, r_high - r_low)
  end do
  print '(5es22.12)', mean, widest
end program guiding_center
