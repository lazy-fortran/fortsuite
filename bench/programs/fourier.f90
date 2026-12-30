! Fast Fourier transform with stored factors, complex numbers, and a convolution
module transforms
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  subroutine make_factors(w)
    complex(dp), intent(out) :: w(0:)
    real(dp), parameter :: pi = acos(-1.0_dp)
    integer :: k
    do k = 0, size(w) - 1
      w(k) = exp(cmplx(0.0_dp, -pi*k/size(w), dp))
    end do
  end subroutine make_factors

  subroutine transform(x, w, inverse)
    complex(dp), intent(inout) :: x(0:)
    complex(dp), intent(in) :: w(0:)
    logical, intent(in) :: inverse
    complex(dp) :: t, f
    integer :: n, i, j, k, half, step, bit
    n = size(x)
    j = 0
    do i = 1, n - 1
      bit = n/2
      do while (iand(j, bit) /= 0)
        j = ieor(j, bit)
        bit = bit/2
      end do
      j = ior(j, bit)
      if (i < j) then
        t = x(i)
        x(i) = x(j)
        x(j) = t
      end if
    end do
    half = 1
    do while (half < n)
      step = n/(2*half)
      do i = 0, n - 1, 2*half
        do k = 0, half - 1
          f = w(k*step)
          if (inverse) f = conjg(f)
          t = f*x(i + k + half)
          x(i + k + half) = x(i + k) - t
          x(i + k) = x(i + k) + t
        end do
      end do
      half = 2*half
    end do
    if (inverse) x = x/n
  end subroutine transform
end module transforms

program fourier
  use transforms
  implicit none
  integer, parameter :: n = 8192
  complex(dp) :: a(0:n - 1), b(0:n - 1), w(0:n/2 - 1)
  integer :: i, r
  call make_factors(w)
  do i = 0, n - 1
    a(i) = cmplx(sin(0.01_dp*i), 0.0_dp, dp)
    b(i) = cmplx(exp(-0.05_dp*i), 0.0_dp, dp)
  end do
  call transform(b, w, .false.)
  b = b/sum(abs(b))*n
  do r = 1, 200
    call transform(a, w, .false.)
    a = a*b
    call transform(a, w, .true.)
    a = a/maxval(abs(a))
  end do
  print '(3es18.7)', real(a(1)), real(a(n/2)), sum(abs(a))
end program fourier
