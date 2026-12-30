! A binary search tree with pointers: insertion, search, order, depth, and removal
module trees
  implicit none
  type :: node
    integer :: key = 0, count = 0
    type(node), pointer :: left => null(), right => null()
  end type node
contains
  recursive subroutine insert(t, key)
    type(node), pointer, intent(inout) :: t
    integer, intent(in) :: key
    if (.not. associated(t)) then
      allocate (t)
      t%key = key
      t%count = 1
    else if (key < t%key) then
      call insert(t%left, key)
    else if (key > t%key) then
      call insert(t%right, key)
    else
      t%count = t%count + 1
    end if
  end subroutine insert

  function find(t, key) result(count)
    type(node), pointer, intent(in) :: t
    integer, intent(in) :: key
    integer :: count
    type(node), pointer :: p
    p => t
    count = 0
    do while (associated(p))
      if (key == p%key) then
        count = p%count
        return
      end if
      if (key < p%key) then
        p => p%left
      else
        p => p%right
      end if
    end do
  end function find

  recursive function depth(t) result(d)
    type(node), pointer, intent(in) :: t
    integer :: d
    d = 0
    if (associated(t)) d = 1 + max(depth(t%left), depth(t%right))
  end function depth

  recursive subroutine collect(t, keys, n)
    type(node), pointer, intent(in) :: t
    integer, intent(inout) :: keys(:), n
    if (.not. associated(t)) return
    call collect(t%left, keys, n)
    n = n + 1
    keys(n) = t%key
    call collect(t%right, keys, n)
  end subroutine collect

  recursive subroutine remove(t)
    type(node), pointer, intent(inout) :: t
    if (.not. associated(t)) return
    call remove(t%left)
    call remove(t%right)
    deallocate (t)
  end subroutine remove
end module trees

program search_tree
  use trees
  implicit none
  integer, parameter :: many = 20000
  type(node), pointer :: root
  integer :: keys(many), i, r, x, n, found, deepest, wrong
  found = 0
  deepest = 0
  wrong = 0
  x = 4711
  do r = 1, 6
    root => null()
    do i = 1, many
      x = mod(x*1103 + 12345, 65536)
      call insert(root, x)
    end do
    do i = 1, 4*many
      found = found + find(root, mod(i*37, 65536))
    end do
    n = 0
    call collect(root, keys, n)
    do i = 2, n
      if (keys(i) <= keys(i - 1)) wrong = wrong + 1
    end do
    deepest = max(deepest, depth(root))
    call remove(root)
  end do
  print '(4i12)', found, deepest, n, wrong
end program search_tree
