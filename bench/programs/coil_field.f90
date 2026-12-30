! The magnetic field of twisted coils made of straight pieces of wire, and its flux through a surface
module coils
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: coil
    real(dp) :: current
    real(dp), allocatable :: points(:, :)
  end type coil
contains
  subroutine make_coil(c, number, pieces)
    type(coil), intent(out) :: c
    integer, intent(in) :: number, pieces
    real(dp) :: angle, around, radius
    integer :: i
    allocate (c%points(3, 0:pieces))
    c%current = 1.0_dp + 0.1_dp*mod(number, 3)
    around = 6.283185307179586_dp*number/12
    do i = 0, pieces
      angle = 6.283185307179586_dp*i/pieces
      radius = 3.0_dp + (1.0_dp + 0.1_dp*cos(3*angle))*cos(angle)
      c%points(1, i) = radius*cos(around + 0.1_dp*sin(2*angle))
      c%points(2, i) = radius*sin(around + 0.1_dp*sin(2*angle))
      c%points(3, i) = 1.2_dp*sin(angle)
    end do
  end subroutine make_coil

  function field(set, x) result(b)
    type(coil), intent(in) :: set(:)
    real(dp), intent(in) :: x(3)
    real(dp) :: b(3), first(3), second(3), r1, r2, factor
    integer :: i, k
    b = 0
    do k = 1, size(set)
      first = x - set(k)%points(:, 0)
      r1 = norm2(first)
      do i = 1, ubound(set(k)%points, 2)
        second = x - set(k)%points(:, i)
        r2 = sqrt(dot_product(second, second))
        factor = set(k)%current*(r1 + r2)/(r1*r2*(r1*r2 + dot_product(first, second)))
        b = b + factor*cross(first, second)
        first = second
        r1 = r2
      end do
    end do
  end function field

  pure function cross(a, b) result(c)
    real(dp), intent(in) :: a(3), b(3)
    real(dp) :: c(3)
    c(1) = a(2)*b(3) - a(3)*b(2)
    c(2) = a(3)*b(1) - a(1)*b(3)
    c(3) = a(1)*b(2) - a(2)*b(1)
  end function cross
end module coils

program coil_field
  use coils
  implicit none
  type(coil) :: set(12)
  real(dp) :: b(3), x(3), flux, strongest, theta, r
  integer :: i, j
  do i = 1, 12
    call make_coil(set(i), i, 80)
  end do
  flux = 0
  strongest = 0
  do j = 1, 96
    do i = 1, 100
      theta = 6.283185307179586_dp*i/100
      r = 0.005_dp*j
      x = [3.0_dp + r*cos(theta), 0.0_dp, r*sin(theta)]
      b = field(set, x)
      flux = flux + b(2)*r
      strongest = max(strongest, sqrt(sum(b**2)))
    end do
  end do
  print '(2es20.10)', flux, strongest
end program coil_field
