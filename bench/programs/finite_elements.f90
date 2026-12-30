! Poisson equation with linear triangles: assembly into compressed rows and conjugate gradients
module elements
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: matrix_t
    integer, allocatable :: first(:), column(:)
    real(dp), allocatable :: value(:)
  end type matrix_t
contains
  subroutine pattern(n, triangles, a)
    integer, intent(in) :: n, triangles(:, :)
    type(matrix_t), intent(out) :: a
    integer, allocatable :: list(:, :), count(:)
    integer :: e, i, j, k, p, q
    allocate (list(9, n), count(n), a%first(n + 1))
    count = 0
    do e = 1, size(triangles, 2)
      do i = 1, 3
        p = triangles(i, e)
        do j = 1, 3
          q = triangles(j, e)
          if (any(list(:count(p), p) == q)) cycle
          count(p) = count(p) + 1
          list(count(p), p) = q
        end do
      end do
    end do
    a%first(1) = 1
    do i = 1, n
      do j = 2, count(i)                             ! columns in order
        q = list(j, i)
        k = j - 1
        do while (k >= 1)
          if (list(k, i) <= q) exit
          list(k + 1, i) = list(k, i)
          k = k - 1
        end do
        list(k + 1, i) = q
      end do
      a%first(i + 1) = a%first(i) + count(i)
    end do
    allocate (a%column(a%first(n + 1) - 1), a%value(a%first(n + 1) - 1))
    do i = 1, n
      a%column(a%first(i):a%first(i + 1) - 1) = list(:count(i), i)
    end do
    a%value = 0
  end subroutine pattern

  subroutine assemble(x, y, triangles, a, b)
    real(dp), intent(in) :: x(:), y(:)
    integer, intent(in) :: triangles(:, :)
    type(matrix_t), intent(inout) :: a
    real(dp), intent(inout) :: b(:)
    real(dp) :: gx(3), gy(3), area
    integer :: e, i, j, k, t(3)
    do e = 1, size(triangles, 2)
      t = triangles(:, e)
      gx = [y(t(2)) - y(t(3)), y(t(3)) - y(t(1)), y(t(1)) - y(t(2))]
      gy = [x(t(3)) - x(t(2)), x(t(1)) - x(t(3)), x(t(2)) - x(t(1))]
      area = 0.5_dp*(gx(1)*gy(2) - gx(2)*gy(1))
      do i = 1, 3
        b(t(i)) = b(t(i)) + area/3.0_dp
        do j = 1, 3
          do k = a%first(t(i)), a%first(t(i) + 1) - 1
            if (a%column(k) == t(j)) exit
          end do
          a%value(k) = a%value(k) + (gx(i)*gx(j) + gy(i)*gy(j))/(4.0_dp*area)
        end do
      end do
    end do
  end subroutine assemble

  subroutine multiply(a, x, y)
    type(matrix_t), intent(in) :: a
    real(dp), intent(in) :: x(:)
    real(dp), intent(out) :: y(:)
    real(dp) :: s
    integer :: i, k
    do i = 1, size(y)
      s = 0
      do k = a%first(i), a%first(i + 1) - 1
        s = s + a%value(k)*x(a%column(k))
      end do
      y(i) = s
    end do
  end subroutine multiply
end module elements

program finite_elements
  use elements
  implicit none
  integer, parameter :: m = 161, n = m*m
  type(matrix_t) :: a
  integer, allocatable :: triangles(:, :)
  real(dp), allocatable :: x(:), y(:), b(:), u(:), r(:), p(:), q(:)
  logical, allocatable :: is_edge(:)
  real(dp) :: alpha, beta, rho, old
  integer :: i, j, k, e, step
  allocate (triangles(3, 2*(m - 1)**2), x(n), y(n), b(n), u(n), r(n), p(n), q(n), is_edge(n))
  do j = 1, m
    do i = 1, m
      k = i + (j - 1)*m
      x(k) = (i - 1.0_dp)/(m - 1)
      y(k) = (j - 1.0_dp)/(m - 1)
      is_edge(k) = i == 1 .or. i == m .or. j == 1 .or. j == m
    end do
  end do
  e = 0
  do j = 1, m - 1
    do i = 1, m - 1
      k = i + (j - 1)*m
      triangles(:, e + 1) = [k, k + 1, k + m]
      triangles(:, e + 2) = [k + 1, k + m + 1, k + m]
      e = e + 2
    end do
  end do
  call pattern(n, triangles, a)
  b = 0
  call assemble(x, y, triangles, a, b)
  do i = 1, n
    do k = a%first(i), a%first(i + 1) - 1
      if (is_edge(i) .or. is_edge(a%column(k))) a%value(k) = merge(1.0_dp, 0.0_dp, a%column(k) == i)
    end do
    if (is_edge(i)) b(i) = 0
  end do
  u = 0
  r = b
  p = r
  rho = dot_product(r, r)
  do step = 1, 400
    call multiply(a, p, q)
    alpha = rho/dot_product(p, q)
    u = u + alpha*p
    r = r - alpha*q
    old = rho
    rho = dot_product(r, r)
    if (rho < 1.0e-24_dp) exit
    beta = rho/old
    p = r + beta*p
  end do
  print '(2es20.9)', maxval(u), sum(u)/n
end program finite_elements
