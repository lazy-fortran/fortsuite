! Associated Legendre functions on a grid of points, moments of a field, and the field from its moments
module spherical
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  pure subroutine legendre(x, p)              ! p(m, l), normalised
    real(dp), intent(in) :: x
    real(dp), intent(out) :: p(0:, 0:)
    real(dp) :: s
    integer :: l, m, top
    top = ubound(p, 2)
    s = sqrt(1 - x*x)
    p = 0
    p(0, 0) = sqrt(0.5_dp)
    do l = 1, top
      p(l, l) = -sqrt((2*l + 1)/(2.0_dp*l))*s*p(l - 1, l - 1)
    end do
    do l = 1, top
      p(l - 1, l) = sqrt(2.0_dp*l + 1)*x*p(l - 1, l - 1)
      do m = 0, l - 2
        p(m, l) = sqrt((4.0_dp*l*l - 1)/(l*l - m*m))*(x*p(m, l - 1) - sqrt(((l - 1.0_dp)**2 - m*m)/(4*(l - 1.0_dp)**2 - 1))*p(m, l - 2))
      end do
    end do
  end subroutine legendre
end module spherical

program legendre_moments
  use spherical
  implicit none
  integer, parameter :: top = 24, points = 200, turns = 80
  real(dp) :: p(0:top, 0:top), moment(0:top, 0:top), back(points), field(points), x, w, error
  integer :: i, m, l, r
  error = 0
  moment = 0
  do r = 1, turns
    do i = 1, points
      x = -1 + (i - 0.5_dp)*2/points
      field(i) = exp(-x*x*mod(r, 9))*(1 + x)
    end do
    moment = 0
    w = 2.0_dp/points
    do i = 1, points
      x = -1 + (i - 0.5_dp)*2/points
      call legendre(x, p)
      do l = 0, top
        do m = 0, l
          moment(m, l) = moment(m, l) + w*field(i)*p(m, l)
        end do
      end do
    end do
    do i = 1, points
      x = -1 + (i - 0.5_dp)*2/points
      call legendre(x, p)
      back(i) = sum(moment(0, :)*p(0, :))
    end do
    error = max(error, maxval(abs(back - field)))
  end do
  print '(3es16.7)', sum(moment(0, :)**2), moment(3, 7), merge(0.0_dp, 1.0_dp, error < 0.1_dp)
end program legendre_moments
