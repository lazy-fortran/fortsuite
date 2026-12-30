! Smooth curve through noisy points: covariance matrix, factorization, prediction with its error
module covariance
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: kernel
    real(dp) :: height, width, noise
  end type kernel
contains
  subroutine fill(k, x, a)
    type(kernel), intent(in) :: k
    real(dp), intent(in) :: x(:, :)
    real(dp), intent(out) :: a(:, :)
    integer :: i, j
    do j = 1, size(x, 2)
      do i = j, size(x, 2)
        a(i, j) = k%height*exp(-sum((x(:, i) - x(:, j))**2)/(2*k%width**2))
        a(j, i) = a(i, j)
      end do
      a(j, j) = a(j, j) + k%noise
    end do
  end subroutine fill

  subroutine factorize(a)
    real(dp), intent(inout) :: a(:, :)
    integer :: i, j, k, n
    n = size(a, 1)
    do j = 1, n
      do k = 1, j - 1
        do i = j, n
          a(i, j) = a(i, j) - a(i, k)*a(j, k)
        end do
      end do
      a(j, j) = sqrt(a(j, j))
      a(j + 1:, j) = a(j + 1:, j)/a(j, j)
    end do
  end subroutine factorize

  pure function solve_lower(l, b) result(x)
    real(dp), intent(in) :: l(:, :), b(:)
    real(dp) :: x(size(b))
    integer :: j
    x = b
    do j = 1, size(b)
      x(j) = x(j)/l(j, j)
      x(j + 1:) = x(j + 1:) - x(j)*l(j + 1:, j)
    end do
  end function solve_lower

  pure function solve_upper(l, b) result(x)
    real(dp), intent(in) :: l(:, :), b(:)
    real(dp) :: x(size(b))
    integer :: j
    do j = size(b), 1, -1
      x(j) = (b(j) - dot_product(l(j + 1:, j), x(j + 1:)))/l(j, j)
    end do
  end function solve_upper

  real(dp) function log_determinant(l)
    real(dp), intent(in) :: l(:, :)
    integer :: i
    log_determinant = 0
    do i = 1, size(l, 1)
      log_determinant = log_determinant + 2*log(l(i, i))
    end do
  end function log_determinant
end module covariance

program gaussian_process
  use covariance
  implicit none
  integer, parameter :: n = 320
  real(dp) :: x(3, n), y(n), a(n, n), w(n), s(n), best, likelihood, at(3), mean, variance
  type(kernel) :: k, chosen
  integer :: i, j, seed
  seed = 17
  do i = 1, n
    do j = 1, 3
      seed = mod(seed*421 + 1663, 7875)
      x(j, i) = real(seed, dp)/7875
    end do
    y(i) = sin(5*x(1, i)) + x(2, i)**2 - 0.5_dp*x(3, i)
  end do
  best = -huge(1.0_dp)
  do i = 1, 24
    k = kernel(1.5_dp, 0.2_dp + 0.05_dp*i, 1.0e-3_dp)
    call fill(k, x, a)
    call factorize(a)
    w = solve_lower(a, y)
    likelihood = -0.5_dp*dot_product(w, w) - 0.5_dp*log_determinant(a)
    if (likelihood > best) then
      best = likelihood
      chosen = k
    end if
  end do
  call fill(chosen, x, a)
  call factorize(a)
  w = solve_upper(a, solve_lower(a, y))
  mean = 0
  variance = 0
  do i = 1, 300
    at = [0.003_dp*i, 0.5_dp, 0.7_dp]
    do j = 1, n
      s(j) = chosen%height*exp(-sum((x(:, j) - at)**2)/(2*chosen%width**2))
    end do
    mean = mean + dot_product(s, w)
    s = solve_lower(a, s)
    variance = variance + chosen%height - dot_product(s, s)
  end do
  print '(f8.3, 3es18.9)', chosen%width, best, mean, variance
end program gaussian_process
