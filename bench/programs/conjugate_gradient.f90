! Conjugate gradients with a sparse matrix in rows and a diagonal preconditioner
module sparse_rows
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: matrix
    integer, allocatable :: first(:), column(:)
    real(dp), allocatable :: value(:)
  end type matrix
contains
  function laplacian(n) result(a)
    integer, intent(in) :: n
    type(matrix) :: a
    integer :: i, j, row, k
    allocate (a%first(n*n + 1), a%column(5*n*n), a%value(5*n*n))
    k = 0
    do j = 1, n
      do i = 1, n
        row = (j - 1)*n + i
        a%first(row) = k + 1
        if (j > 1) call add(row - n, -1.0_dp)
        if (i > 1) call add(row - 1, -1.0_dp - 0.1_dp*mod(j, 2))
        call add(row, 4.3_dp)
        if (i < n) call add(row + 1, -1.0_dp - 0.1_dp*mod(j, 2))
        if (j < n) call add(row + n, -1.0_dp)
      end do
    end do
    a%first(n*n + 1) = k + 1
  contains
    subroutine add(c, v)
      integer, intent(in) :: c
      real(dp), intent(in) :: v
      k = k + 1
      a%column(k) = c
      a%value(k) = v
    end subroutine add
  end function laplacian

  subroutine multiply(a, x, y)
    type(matrix), intent(in) :: a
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

  subroutine solve(a, b, x, tolerance, rounds)
    type(matrix), intent(in) :: a
    real(dp), intent(in) :: b(:), tolerance
    real(dp), intent(out) :: x(:)
    integer, intent(out) :: rounds
    real(dp), dimension(size(b)) :: r, p, q, z, d
    real(dp) :: rz, before, alpha
    integer :: i, k
    do i = 1, size(b)
      do k = a%first(i), a%first(i + 1) - 1
        if (a%column(k) == i) d(i) = 1/a%value(k)
      end do
    end do
    x = 0
    r = b
    z = d*r
    p = z
    rz = dot_product(r, z)
    do rounds = 1, 2000
      call multiply(a, p, q)
      alpha = rz/dot_product(p, q)
      x = x + alpha*p
      r = r - alpha*q
      if (sqrt(dot_product(r, r)) < tolerance) exit
      z = d*r
      before = rz
      rz = dot_product(r, z)
      p = z + rz/before*p
    end do
  end subroutine solve
end module sparse_rows

program conjugate_gradient
  use sparse_rows
  implicit none
  integer, parameter :: n = 120
  type(matrix) :: a
  real(dp) :: b(n*n), x(n*n)
  integer :: i, k, rounds, total
  a = laplacian(n)
  total = 0
  do k = 1, 8
    b = [(sin(0.01_dp*i*k), i = 1, n*n)]
    call solve(a, b, x, 1.0e-9_dp, rounds)
    total = total + rounds
  end do
  print '(2es18.8, i6)', sum(x), maxval(abs(x)), merge(1, 0, total > 0)
end program conjugate_gradient
