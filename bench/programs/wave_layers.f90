! Light through a stack of absorbing layers: products of complex matrices for many colours and angles
module layers
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  complex(dp), parameter :: i_unit = (0.0_dp, 1.0_dp)
  type :: layer
    complex(dp) :: index
    real(dp) :: thickness
  end type layer
contains
  pure function matrix_of(l, wavenumber, sine) result(m)
    type(layer), intent(in) :: l
    real(dp), intent(in) :: wavenumber, sine
    complex(dp) :: m(2, 2), cosine, phase, admittance
    cosine = sqrt(1 - (sine/l%index)**2)
    phase = wavenumber*l%thickness*l%index*cosine
    admittance = l%index*cosine
    m(1, 1) = cos(phase)
    m(2, 2) = m(1, 1)
    m(1, 2) = i_unit*sin(phase)/admittance
    m(2, 1) = i_unit*sin(phase)*admittance
  end function matrix_of

  pure subroutine shine(stack, wavenumber, sine, reflected, passed)
    type(layer), intent(in) :: stack(:)
    real(dp), intent(in) :: wavenumber, sine
    real(dp), intent(out) :: reflected, passed
    complex(dp) :: m(2, 2), b, c, r, t
    real(dp) :: outside
    integer :: k
    m = reshape([(1.0_dp, 0.0_dp), (0.0_dp, 0.0_dp), (0.0_dp, 0.0_dp), (1.0_dp, 0.0_dp)], [2, 2])
    do k = 1, size(stack)
      m = matmul(m, matrix_of(stack(k), wavenumber, sine))
    end do
    outside = sqrt(1 - sine**2)
    b = m(1, 1) + m(1, 2)*outside
    c = m(2, 1) + m(2, 2)*outside
    r = (outside*b - c)/(outside*b + c)
    t = 2*outside/(outside*b + c)
    reflected = abs(r)**2
    passed = real(t*conjg(t), dp)
  end subroutine shine
end module layers

program wave_layers
  use layers
  implicit none
  type(layer) :: stack(20)
  real(dp) :: reflected, passed, sums(2), largest
  integer :: i, j, k
  do k = 1, 20
    if (mod(k, 2) == 0) then
      stack(k) = layer((1.46_dp, 0.0_dp), 0.094_dp)
    else
      stack(k) = layer(cmplx(2.35_dp, -0.001_dp*k, dp), 0.058_dp)
    end if
  end do
  sums = 0
  largest = 0
  do j = 1, 60
    do i = 1, 500
      call shine(stack, 6.283185307179586_dp/(0.4_dp + 0.0006_dp*i), 0.015_dp*j, reflected, passed)
      sums = sums + [reflected, passed]
      largest = max(largest, 1 - reflected - passed)
    end do
  end do
  print '(3es20.10)', sums, largest
end program wave_layers
