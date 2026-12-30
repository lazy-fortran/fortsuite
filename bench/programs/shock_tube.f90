! A gas behind a burst wall: finite volumes with limited slopes and the approximate flux of Harten, Lax and van Leer
module gas
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp), parameter :: gamma = 1.4_dp
  type :: state
    real(dp) :: density, momentum, energy
  end type state
  interface operator(+)
    module procedure add
  end interface
  interface operator(-)
    module procedure subtract
  end interface
  interface operator(*)
    module procedure multiply
  end interface
contains
  elemental type(state) function add(a, b)
    type(state), intent(in) :: a, b
    add = state(a%density + b%density, a%momentum + b%momentum, a%energy + b%energy)
  end function add

  elemental type(state) function subtract(a, b)
    type(state), intent(in) :: a, b
    subtract = state(a%density - b%density, a%momentum - b%momentum, a%energy - b%energy)
  end function subtract

  elemental type(state) function multiply(s, a)
    real(dp), intent(in) :: s
    type(state), intent(in) :: a
    multiply = state(s*a%density, s*a%momentum, s*a%energy)
  end function multiply

  elemental real(dp) function pressure(u)
    type(state), intent(in) :: u
    pressure = (gamma - 1)*(u%energy - 0.5_dp*u%momentum**2/u%density)
  end function pressure

  elemental type(state) function flux(u)
    type(state), intent(in) :: u
    real(dp) :: v, p
    v = u%momentum/u%density
    p = pressure(u)
    flux = state(u%momentum, u%momentum*v + p, (u%energy + p)*v)
  end function flux

  elemental type(state) function flux_between(l, r) result(f)
    type(state), intent(in) :: l, r
    real(dp) :: cl, cr, vl, vr, sl, sr
    vl = l%momentum/l%density
    vr = r%momentum/r%density
    cl = sqrt(gamma*pressure(l)/l%density)
    cr = sqrt(gamma*pressure(r)/r%density)
    sl = min(vl - cl, vr - cr)
    sr = max(vl + cl, vr + cr)
    if (sl >= 0) then
      f = flux(l)
    else if (sr <= 0) then
      f = flux(r)
    else
      f = (1/(sr - sl))*(sr*flux(l) - sl*flux(r) + (sl*sr)*(r - l))
    end if
  end function flux_between

  elemental real(dp) function limited(a, b)
    real(dp), intent(in) :: a, b
    limited = 0
    if (a*b > 0) limited = sign(min(abs(a), abs(b)), a)
  end function limited

  elemental type(state) function slope(a, b, c)
    type(state), intent(in) :: a, b, c
    slope%density = limited(b%density - a%density, c%density - b%density)
    slope%momentum = limited(b%momentum - a%momentum, c%momentum - b%momentum)
    slope%energy = limited(b%energy - a%energy, c%energy - b%energy)
  end function slope
end module gas

program shock_tube
  use gas
  implicit none
  integer, parameter :: n = 1500
  type(state) :: u(0:n + 1), change(0:n + 1), f(0:n)
  real(dp) :: time, dt, dx, fastest
  integer :: i, steps
  dx = 1.0_dp/n
  do i = 0, n + 1
    if (i <= n/2) then
      u(i) = state(1.0_dp, 0.0_dp, 1.0_dp/(gamma - 1))
    else
      u(i) = state(0.125_dp, 0.0_dp, 0.1_dp/(gamma - 1))
    end if
  end do
  time = 0
  steps = 0
  change = state(0.0_dp, 0.0_dp, 0.0_dp)
  do while (time < 0.2_dp)
    fastest = 0
    do i = 1, n
      fastest = max(fastest, abs(u(i)%momentum/u(i)%density) + sqrt(gamma*pressure(u(i))/u(i)%density))
    end do
    dt = 0.4_dp*dx/fastest
    change(1:n) = slope(u(0:n - 1), u(1:n), u(2:n + 1))
    do i = 0, n
      f(i) = flux_between(u(i) + 0.5_dp*change(i), u(i + 1) - 0.5_dp*change(i + 1))
    end do
    do i = 1, n
      u(i) = u(i) - (dt/dx)*(f(i) - f(i - 1))
    end do
    u(0) = u(1)
    u(n + 1) = u(n)
    time = time + dt
    steps = steps + 1
  end do
  print '(i6, 4es20.10)', steps, u(n/4)%density, u(n/2)%density, u(7*n/10)%density, sum(u%energy)*dx
end program shock_tube
