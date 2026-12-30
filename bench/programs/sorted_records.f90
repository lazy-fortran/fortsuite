! Records are sorted by merging, searched by bisection, and joined in a linked list
module records
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  type :: record_t
    integer :: key
    real :: weight
    character(len=8) :: name
  end type record_t
  type :: link_t
    integer :: key
    type(link_t), pointer :: next => null()
  end type link_t
contains
  recursive subroutine sort(a, work)
    type(record_t), intent(inout) :: a(:)
    type(record_t), intent(inout) :: work(:)
    type(record_t) :: t
    integer :: half, i, j, k, n
    n = size(a)
    if (n <= 12) then
      do i = 2, n
        t = a(i)
        j = i - 1
        do while (j >= 1)
          if (.not. is_before(t, a(j))) exit
          a(j + 1) = a(j)
          j = j - 1
        end do
        a(j + 1) = t
      end do
      return
    end if
    half = n/2
    call sort(a(:half), work(:half))
    call sort(a(half + 1:), work(half + 1:))
    work(:half) = a(:half)
    i = 1
    j = half + 1
    k = 1
    do while (i <= half)
      if (j > n) then
        a(k) = work(i)
        i = i + 1
      else if (is_before(a(j), work(i))) then
        a(k) = a(j)
        j = j + 1
      else
        a(k) = work(i)
        i = i + 1
      end if
      k = k + 1
    end do
  end subroutine sort

  pure logical function is_before(a, b)
    type(record_t), intent(in) :: a, b
    is_before = a%key < b%key
    if (a%key == b%key) is_before = a%name < b%name
  end function is_before

  pure integer function find(a, key)
    type(record_t), intent(in) :: a(:)
    integer, intent(in) :: key
    integer :: low, high, middle
    low = 1
    high = size(a) + 1
    do while (low < high)
      middle = (low + high)/2
      if (a(middle)%key < key) then
        low = middle + 1
      else
        high = middle
      end if
    end do
    find = low
  end function find
end module records

program sorted_records
  use records
  implicit none
  integer, parameter :: n = 100000
  type(record_t), allocatable :: a(:), work(:)
  type(link_t), pointer :: first, link
  integer(int64) :: seed, total
  integer :: i, r, k
  allocate (a(n), work(n))
  seed = 12345
  total = 0
  do r = 1, 1
    do i = 1, n
      seed = mod(seed*1103515245_int64 + 12345_int64, 2147483648_int64)
      a(i)%key = int(mod(seed/65536, 30011_int64))
      a(i)%weight = real(i)
      write (a(i)%name, '(i8.8)') i
    end do
    call sort(a, work)
    do i = 1, n
      k = find(a, mod(i*37, 30011))
      if (k <= n) total = total + a(k)%key*mod(i, 5) + int(a(k)%weight)
    end do
  end do
  nullify (first)
  do i = 1, n
    allocate (link)
    link%key = a(i)%key
    link%next => first
    first => link
  end do
  do while (associated(first))
    total = total + ieor(first%key, 85)
    link => first
    first => first%next
    deallocate (link)
  end do
  print '(i20, 2i10)', total, a(1)%key, a(n)%key
end program sorted_records
