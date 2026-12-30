! A text packed by repeated phrases with a hash table, and unpacked again
module packing
  implicit none
  integer, parameter :: window = 4096, shortest = 4, longest = 60
  type :: token
    integer :: distance, length
    character(len=1) :: letter
  end type token
contains
  subroutine pack_text(text, tokens, n)
    character(len=*), intent(in) :: text
    type(token), intent(out) :: tokens(:)
    integer, intent(out) :: n
    integer :: head(0:4095), before(len(text)), at, place, best, best_length, length, tries, h, i
    head = 0
    n = 0
    at = 1
    do while (at <= len(text))
      best = 0
      best_length = 0
      if (at + shortest - 1 <= len(text)) then
        place = head(key(text(at:at + shortest - 1)))
        tries = 0
        do while (place > 0 .and. tries < 16)
          if (at - place > window) exit
          length = 0
          do while (length < longest .and. at + length <= len(text))
            if (text(place + length:place + length) /= text(at + length:at + length)) exit
            length = length + 1
          end do
          if (length > best_length) then
            best_length = length
            best = place
          end if
          place = before(place)
          tries = tries + 1
        end do
      end if
      n = n + 1
      if (best_length < shortest) best_length = 1
      tokens(n) = token(merge(at - best, 0, best_length > 1), best_length, text(at:at))
      do i = at, at + best_length - 1
        if (i + shortest - 1 > len(text)) exit
        h = key(text(i:i + shortest - 1))
        before(i) = head(h)
        head(h) = i
      end do
      at = at + best_length
    end do
  end subroutine pack_text

  pure function key(word) result(h)
    character(len=shortest), intent(in) :: word
    integer :: h, i
    h = 0
    do i = 1, shortest
      h = iand(h*33 + iachar(word(i:i)), 4095)
    end do
  end function key

  subroutine unpack_text(tokens, text, length)
    type(token), intent(in) :: tokens(:)
    character(len=*), intent(out) :: text
    integer, intent(out) :: length
    integer :: i, k
    length = 0
    do i = 1, size(tokens)
      if (tokens(i)%distance == 0) then
        length = length + 1
        text(length:length) = tokens(i)%letter
      else
        do k = 1, tokens(i)%length
          length = length + 1
          text(length:length) = text(length - tokens(i)%distance:length - tokens(i)%distance)
        end do
      end if
    end do
  end subroutine unpack_text
end module packing

program text_packing
  use packing
  implicit none
  character(len=7), parameter :: words(12) = [character(len=7) :: 'plasma', 'field', 'the', 'of', 'orbit', 'drift', 'and', 'wave', &
                                              'in', 'a', 'torus', 'is']
  character(len=60000) :: text, copy
  type(token), allocatable :: tokens(:)
  integer :: at, x, k, n, length, r, total
  allocate (tokens(len(text)))
  total = 0
  x = 77
  do r = 1, 30
    at = 0
    text = ' '
    do while (at < len(text) - 8)
      x = mod(x*137 + 29, 30011)
      k = mod(x/7, 12) + 1
      text(at + 1:at + len_trim(words(k))) = trim(words(k))
      at = at + len_trim(words(k)) + 1
    end do
    call pack_text(text, tokens, n)
    call unpack_text(tokens(:n), copy, length)
    if (copy(:length) /= text(:length) .or. length /= len(text)) print *, 'wrong'
    total = total + n
  end do
  print '(2i10)', total, length
end program text_packing
