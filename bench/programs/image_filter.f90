! An image of 8-bit pixels: blur in two directions, edges, histogram, and output in ASCII digits
module images
  use, intrinsic :: iso_fortran_env, only: int8, int32
  implicit none
contains
  subroutine blur(from, to)
    integer(int32), intent(in) :: from(:, :)
    integer(int32), intent(out) :: to(:, :)
    integer(int32) :: middle(size(from, 1), size(from, 2))
    integer :: i, j, n, m
    n = size(from, 1)
    m = size(from, 2)
    middle(1:2, :) = from(1:2, :)
    middle(n - 1:n, :) = from(n - 1:n, :)
    do j = 1, m
      do i = 3, n - 2
        middle(i, j) = (from(i - 2, j) + 4*from(i - 1, j) + 6*from(i, j) + 4*from(i + 1, j) + from(i + 2, j) + 8)/16
      end do
    end do
    to(:, 1:2) = middle(:, 1:2)
    to(:, m - 1:m) = middle(:, m - 1:m)
    do j = 3, m - 2
      do i = 1, n
        to(i, j) = (middle(i, j - 2) + 4*middle(i, j - 1) + 6*middle(i, j) + 4*middle(i, j + 1) + middle(i, j + 2) + 8)/16
      end do
    end do
  end subroutine blur

  subroutine edges(from, to)
    integer(int32), intent(in) :: from(:, :)
    integer(int32), intent(out) :: to(:, :)
    integer(int32) :: gx, gy
    integer :: i, j
    to = 0
    do j = 2, size(from, 2) - 1
      do i = 2, size(from, 1) - 1
        gx = from(i + 1, j - 1) + 2*from(i + 1, j) + from(i + 1, j + 1) - from(i - 1, j - 1) - 2*from(i - 1, j) - from(i - 1, j + 1)
        gy = from(i - 1, j + 1) + 2*from(i, j + 1) + from(i + 1, j + 1) - from(i - 1, j - 1) - 2*from(i, j - 1) - from(i + 1, j - 1)
        to(i, j) = min(abs(gx) + abs(gy), 255)
      end do
    end do
  end subroutine edges
end module images

program image_filter
  use images
  implicit none
  integer, parameter :: n = 640, m = 480
  integer(int8), allocatable :: pixel(:, :)
  integer(int32), allocatable :: a(:, :), b(:, :)
  integer :: histogram(0:255), i, j, r, check
  allocate (pixel(n, m), a(n, m), b(n, m))
  do j = 1, m
    do i = 1, n
      r = iand(i*i/64 + j*j/32 + 13*ieor(i, j), 255)
      pixel(i, j) = int(merge(r - 256, r, r > 127), int8)
    end do
  end do
  check = 0
  do r = 1, 80
    a = iand(int(pixel, int32), 255)
    call blur(a, b)
    call edges(b, a)
    histogram = 0
    do j = 1, m
      do i = 1, n
        histogram(a(i, j)) = histogram(a(i, j)) + 1
      end do
    end do
    check = ieor(check*3 + histogram(r), iand(sum(a), 65535))
    check = iand(check, 16777215)
    pixel = int(merge(a - 256, a, a > 127), int8)
    pixel(r, :) = int(r, int8)
  end do
  print '(4i12)', check, histogram(0), maxval(a), sum(b)
end program image_filter
