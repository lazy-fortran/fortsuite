! Bodies that attract each other: forces of all pairs, leapfrog steps, energy and momentum
module bodies
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: body
    real(dp) :: x(3), v(3), a(3), mass
  end type body
contains
  subroutine accelerate(b)
    type(body), intent(inout) :: b(:)
    real(dp) :: d(3), r2, factor
    integer :: i, j
    do i = 1, size(b)
      b(i)%a = 0
    end do
    do i = 1, size(b) - 1
      do j = i + 1, size(b)
        d = b(j)%x - b(i)%x
        r2 = dot_product(d, d) + 1.0e-4_dp
        factor = 1/(r2*sqrt(r2))
        b(i)%a = b(i)%a + b(j)%mass*factor*d
        b(j)%a = b(j)%a - b(i)%mass*factor*d
      end do
    end do
  end subroutine accelerate

  function energy(b) result(e)
    type(body), intent(in) :: b(:)
    real(dp) :: e
    integer :: i, j
    e = 0
    do i = 1, size(b)
      e = e + 0.5_dp*b(i)%mass*sum(b(i)%v**2)
      do j = i + 1, size(b)
        e = e - b(i)%mass*b(j)%mass/sqrt(sum((b(i)%x - b(j)%x)**2) + 1.0e-4_dp)
      end do
    end do
  end function energy
end module bodies

program n_body
  use bodies
  implicit none
  integer, parameter :: n = 120, steps = 900
  real(dp), parameter :: dt = 1.0e-4_dp
  type(body) :: b(n)
  real(dp) :: first
  integer :: i, k
  do i = 1, n
    b(i)%x = [cos(1.7_dp*i), sin(2.3_dp*i), cos(0.9_dp*i + 1)]
    b(i)%v = [sin(0.4_dp*i), cos(1.1_dp*i), sin(3.0_dp*i)]
    b(i)%mass = 1.0_dp/n*(1 + mod(i, 3))
  end do
  call accelerate(b)
  first = energy(b)
  do k = 1, steps
    do i = 1, n
      b(i)%v = b(i)%v + 0.5_dp*dt*b(i)%a
      b(i)%x = b(i)%x + dt*b(i)%v
    end do
    call accelerate(b)
    do i = 1, n
      b(i)%v = b(i)%v + 0.5_dp*dt*b(i)%a
    end do
  end do
  print '(4es18.7)', first, energy(b), sum(b%mass*b%v(1)), b(7)%x(2)
end program n_body
