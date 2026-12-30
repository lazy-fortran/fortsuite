! A text is cut into words and numbers, which are counted in a hash table that grows
module tables
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  type :: entry_t
    character(len=:), allocatable :: key
    integer :: count = 0
  end type entry_t
  type :: table_t
    type(entry_t), allocatable :: slot(:)
    integer :: used = 0
  contains
    procedure :: add
    procedure, private :: place
    procedure, private :: grow
  end type table_t
contains
  pure integer function hash(text)
    character(len=*), intent(in) :: text
    integer(int64) :: h
    integer :: i
    h = 5381
    do i = 1, len(text)
      h = iand(ieor(h*33_int64, int(iachar(text(i:i)), int64)), 1073741823_int64)
    end do
    hash = int(h)
  end function hash

  pure integer function place(self, key)
    class(table_t), intent(in) :: self
    character(len=*), intent(in) :: key
    place = iand(hash(key), size(self%slot) - 1) + 1
    do
      if (.not. allocated(self%slot(place)%key)) return
      if (self%slot(place)%key == key) return
      place = place + 1
      if (place > size(self%slot)) place = 1
    end do
  end function place

  subroutine grow(self)
    class(table_t), intent(inout) :: self
    type(entry_t), allocatable :: old(:)
    integer :: i, k
    call move_alloc(self%slot, old)
    allocate (self%slot(2*size(old)))
    do i = 1, size(old)
      if (.not. allocated(old(i)%key)) cycle
      k = self%place(old(i)%key)
      call move_alloc(old(i)%key, self%slot(k)%key)
      self%slot(k)%count = old(i)%count
    end do
  end subroutine grow

  subroutine add(self, key)
    class(table_t), intent(inout) :: self
    character(len=*), intent(in) :: key
    integer :: k
    if (.not. allocated(self%slot)) allocate (self%slot(64))
    if (2*self%used >= size(self%slot)) call self%grow()
    k = self%place(key)
    if (.not. allocated(self%slot(k)%key)) then
      self%slot(k)%key = key
      self%used = self%used + 1
    end if
    self%slot(k)%count = self%slot(k)%count + 1
  end subroutine add
end module tables

program token_table
  use tables
  implicit none
  type(table_t) :: words
  character(len=:), allocatable :: text
  character(len=12) :: number
  integer :: i, first, r, largest, at, letters
  integer(int64) :: numbers
  allocate (character(len=60000) :: text)
  at = 1
  i = 0
  do while (at < len(text) - 40)
    i = i + 1
    write (number, '(i0)') mod(i*7919, 4001)
    text(at:) = 'call v'//trim(number)//'(x, '//trim(number)//') + end'
    at = len_trim(text(:min(at + 45, len(text)))) + 2
  end do
  numbers = 0
  letters = 0
  do r = 1, 40
    i = 1
    do while (i <= len(text))
      select case (text(i:i))
      case ('a':'z', 'A':'Z', '_')
        first = i
        do while (i < len(text))
          if (verify(text(i + 1:i + 1), 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_0123456789') /= 0) exit
          i = i + 1
        end do
        call words%add(text(first:i))
        letters = letters + i - first + 1
      case ('0':'9')
        first = 0
        do while (i <= len(text))
          if (text(i:i) < '0' .or. text(i:i) > '9') exit
          first = 10*first + iachar(text(i:i)) - iachar('0')
          i = i + 1
        end do
        numbers = numbers + first
        cycle
      end select
      i = i + 1
    end do
  end do
  largest = 0
  do i = 1, size(words%slot)
    largest = max(largest, words%slot(i)%count)
  end do
  print '(4i14)', words%used, largest, letters, numbers
end program token_table
