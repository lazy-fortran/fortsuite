! The best common arrangement of two genetic sequences with gaps, by a table of partial solutions, and its trace back
module alignment
  implicit none
  integer, parameter :: gap_start = -11, gap_more = -1
  character(len=4), parameter :: letters = 'ACGT'
contains
  subroutine align(a, b, score, matches)
    character(len=*), intent(in) :: a, b
    integer, intent(out) :: score, matches
    integer :: table(4, 4), h(0:len(a), 0:len(b)), e(0:len(a)), f, i, j, left, up, across
    integer(kind=1) :: from(len(a), len(b))
    integer :: ca(len(a)), cb
    table = -4
    do i = 1, 4
      table(i, i) = 5
    end do
    do i = 1, len(a)
      ca(i) = index(letters, a(i:i))
    end do
    h(:, 0) = 0
    h(0, :) = 0
    e = -1000000
    score = 0
    do j = 1, len(b)
      f = -1000000
      cb = index(letters, b(j:j))
      do i = 1, len(a)
        e(i) = max(e(i) + gap_more, h(i, j - 1) + gap_start)
        f = max(f + gap_more, h(i - 1, j) + gap_start)
        across = h(i - 1, j - 1) + table(ca(i), cb)
        h(i, j) = max(0, across, e(i), f)
        if (h(i, j) == 0) then
          from(i, j) = 0_1
        else if (h(i, j) == across) then
          from(i, j) = 1_1
        else if (h(i, j) == e(i)) then
          from(i, j) = 2_1
        else
          from(i, j) = 3_1
        end if
        score = max(score, h(i, j))
      end do
    end do
    matches = 0
    i = 0
    j = 0
    search: do up = 1, len(b)
      do left = 1, len(a)
        if (h(left, up) /= score) cycle
        i = left
        j = up
        exit search
      end do
    end do search
    do while (i > 0 .and. j > 0)
      select case (from(i, j))
      case (1_1)
        if (a(i:i) == b(j:j)) matches = matches + 1
        i = i - 1
        j = j - 1
      case (2_1)
        j = j - 1
      case (3_1)
        i = i - 1
      case default
        exit
      end select
    end do
  end subroutine align
end module alignment

program sequence_alignment
  use alignment
  implicit none
  integer, parameter :: n = 900
  character(len=n) :: a, b
  integer :: i, k, r, x, score, matches, total, all_matches
  x = 5
  total = 0
  all_matches = 0
  do r = 1, 12
    do i = 1, n
      x = mod(x*171, 30269)
      k = mod(x, 4) + 1
      a(i:i) = letters(k:k)
      if (mod(x, 7) == 0) k = mod(k, 4) + 1
      b(n + 1 - mod(i + 5*r, n) - 1:n - mod(i + 5*r, n)) = letters(k:k)
    end do
    b = reversed(b)
    call align(a, b, score, matches)
    total = total + score
    all_matches = all_matches + matches
  end do
  print '(2i10)', total, all_matches
contains
  function reversed(text) result(back)
    character(len=*), intent(in) :: text
    character(len=len(text)) :: back
    integer :: i
    do i = 1, len(text)
      back(i:i) = text(len(text) + 1 - i:len(text) + 1 - i)
    end do
  end function reversed
end program sequence_alignment
