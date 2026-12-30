! Plasma waves in one dimension: a distribution function moved along its characteristics with cubic interpolation
module vlasov
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  integer, parameter :: nx = 128, nv = 256
  real(dp), parameter :: length = 12.566370614359172_dp, vmax = 6.0_dp
  real(dp), parameter :: dx = length/nx, dv = 2*vmax/nv
contains
  subroutine move_in_space(f, dt)
    real(dp), intent(inout) :: f(0:, :)
    real(dp), intent(in) :: dt
    real(dp) :: line(-1:nx + 2), shift, a, w(4)
    integer :: i, j, k, whole
    do j = 1, nv
      shift = -(-vmax + (j - 0.5_dp)*dv)*dt/dx
      whole = floor(shift)
      a = shift - whole
      w = weights(a)
      do i = -1, nx + 2
        k = modulo(i + whole, nx)
        line(i) = f(k, j)
      end do
      do i = 0, nx - 1
        f(i, j) = w(1)*line(i - 1) + w(2)*line(i) + w(3)*line(i + 1) + w(4)*line(i + 2)
      end do
    end do
  end subroutine move_in_space

  subroutine move_in_speed(f, field, dt)
    real(dp), intent(inout) :: f(0:, :)
    real(dp), intent(in) :: field(0:), dt
    real(dp) :: line(nv), shift, w(4), s
    integer :: i, j, k, m, whole
    do i = 0, nx - 1
      shift = field(i)*dt/dv
      whole = floor(shift)
      w = weights(shift - whole)
      line = f(i, :)
      do j = 1, nv
        s = 0
        do m = 1, 4
          k = j + whole + m - 2
          if (k >= 1 .and. k <= nv) s = s + w(m)*line(k)
        end do
        f(i, j) = s
      end do
    end do
  end subroutine move_in_speed

  pure function weights(a) result(w)
    real(dp), intent(in) :: a
    real(dp) :: w(4)
    w(1) = -a*(a - 1)*(a - 2)/6
    w(2) = (a + 1)*(a - 1)*(a - 2)/2
    w(3) = -(a + 1)*a*(a - 2)/2
    w(4) = (a + 1)*a*(a - 1)/6
  end function weights

  subroutine find_field(f, field)
    real(dp), intent(in) :: f(0:, :)
    real(dp), intent(out) :: field(0:)
    real(dp) :: density
    integer :: i
    field(0) = 0
    do i = 1, nx - 1
      density = 1 - 0.5_dp*dv*(sum(f(i - 1, :)) + sum(f(i, :)))
      field(i) = field(i - 1) + dx*density
    end do
    field = field - sum(field)/nx
  end subroutine find_field
end module vlasov

program semi_lagrange
  use vlasov
  implicit none
  real(dp) :: f(0:nx - 1, nv), field(0:nx - 1), v, x, energy
  integer :: i, j, step
  do j = 1, nv
    v = -vmax + (j - 0.5_dp)*dv
    do i = 0, nx - 1
      x = i*dx
      f(i, j) = exp(-v*v/2)/sqrt(6.283185307179586_dp)*(1 + 0.05_dp*cos(0.5_dp*x))
    end do
  end do
  energy = 0
  do step = 1, 400
    call move_in_space(f, 0.05_dp)
    call find_field(f, field)
    energy = energy + 0.5_dp*dx*sum(field**2)
    call move_in_speed(f, field, 0.1_dp)
    call move_in_space(f, 0.05_dp)
  end do
  print '(3es20.10)', energy, sum(f)*dx*dv, maxval(f)
end program semi_lagrange
