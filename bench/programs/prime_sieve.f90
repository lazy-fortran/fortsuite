! Primes by a sieve in segments, twin primes, and factors of numbers
program prime_sieve
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: limit = 20000000, segment = 32768, root = 4473
  logical :: is_small(root)
  logical, allocatable :: is_prime(:)
  integer :: small(700), next(700), smalls, i, k, first, last, count, twins, before, n, factors
  integer(int64) :: total
  is_small = .true.
  smalls = 0
  do i = 2, root
    if (.not. is_small(i)) cycle
    smalls = smalls + 1
    small(smalls) = i
    next(smalls) = i*i
    is_small(i*i:root:i) = .false.
  end do
  allocate (is_prime(0:segment - 1))
  count = 0
  twins = 0
  before = 0
  total = 0
  do first = 0, limit - 1, segment
    last = min(first + segment, limit) - 1
    is_prime = .true.
    if (first == 0) is_prime(0:1) = .false.
    do k = 1, smalls
      if (next(k) > last) cycle
      do i = next(k), last, small(k)
        is_prime(i - first) = .false.
      end do
      next(k) = i
    end do
    do i = first, last
      if (.not. is_prime(i - first)) cycle
      count = count + 1
      total = total + i
      if (i - before == 2) twins = twins + 1
      before = i
    end do
  end do
  factors = 0
  do i = 100001, 104000
    n = i
    do k = 1, smalls
      if (small(k)*small(k) > n) exit
      do while (mod(n, small(k)) == 0)
        n = n/small(k)
        factors = factors + 1
      end do
    end do
    if (n > 1) factors = factors + 1
  end do
  print '(4i16)', count, twins, total, factors
end program prime_sieve
