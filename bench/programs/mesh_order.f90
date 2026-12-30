! The neighbours of the nodes of a mesh of triangles, a new order of the nodes that keeps neighbours close, and colours
module graphs
  implicit none
  type :: graph
    integer :: nodes
    integer, allocatable :: start(:), next(:)
  end type graph
contains
  subroutine connect(triangles, nodes, g)
    integer, intent(in) :: triangles(:, :), nodes
    type(graph), intent(out) :: g
    integer, allocatable :: count(:), all(:)
    integer :: t, i, a, b, k, p, used
    allocate (count(nodes + 1), source=0)
    do t = 1, size(triangles, 2)
      do i = 1, 3
        count(triangles(i, t)) = count(triangles(i, t)) + 2
      end do
    end do
    allocate (g%start(nodes + 1), all(sum(count)))
    g%nodes = nodes
    g%start(1) = 1
    do i = 1, nodes
      g%start(i + 1) = g%start(i) + count(i)
    end do
    count(:nodes) = g%start(:nodes)
    do t = 1, size(triangles, 2)
      do i = 1, 3
        a = triangles(i, t)
        do k = 1, 2
          b = triangles(mod(i + k - 1, 3) + 1, t)
          all(count(a)) = b
          count(a) = count(a) + 1
        end do
      end do
    end do
    used = 0
    do i = 1, nodes
      p = used + 1
      do k = g%start(i), g%start(i + 1) - 1
        if (any(all(p:used) == all(k))) cycle
        used = used + 1
        all(used) = all(k)
      end do
      g%start(i) = p
    end do
    g%start(nodes + 1) = used + 1
    g%next = all(:used)
  end subroutine connect

  subroutine order_nodes(g, place)
    type(graph), intent(in) :: g
    integer, intent(out) :: place(:)
    integer :: queue(g%nodes), first, last, i, k, a, b, low
    logical :: seen(g%nodes)
    seen = .false.
    last = 0
    first = 1
    do i = 1, g%nodes
      if (seen(i)) cycle
      last = last + 1
      queue(last) = i
      seen(i) = .true.
      do while (first <= last)
        a = queue(first)
        first = first + 1
        low = last + 1
        do k = g%start(a), g%start(a + 1) - 1
          b = g%next(k)
          if (seen(b)) cycle
          seen(b) = .true.
          last = last + 1
          queue(last) = b
        end do
        call sort_by_degree(queue(low:last))
      end do
    end do
    do i = 1, g%nodes
      place(queue(i)) = g%nodes + 1 - i
    end do
  contains
    subroutine sort_by_degree(list)
      integer, intent(inout) :: list(:)
      integer :: i, j, key
      do i = 2, size(list)
        key = list(i)
        j = i - 1
        do while (j >= 1)
          if (degree(list(j)) <= degree(key)) exit
          list(j + 1) = list(j)
          j = j - 1
        end do
        list(j + 1) = key
      end do
    end subroutine sort_by_degree

    integer function degree(node)
      integer, intent(in) :: node
      degree = g%start(node + 1) - g%start(node)
    end function degree
  end subroutine order_nodes

  integer function colours(g)
    type(graph), intent(in) :: g
    integer :: colour(g%nodes), i, c
    colour = 0
    do i = 1, g%nodes
      c = 1
      do while (any(colour(g%next(g%start(i):g%start(i + 1) - 1)) == c))
        c = c + 1
      end do
      colour(i) = c
    end do
    colours = maxval(colour)
  end function colours

  integer function bandwidth(g, place)
    type(graph), intent(in) :: g
    integer, intent(in) :: place(:)
    integer :: i, k
    bandwidth = 0
    do i = 1, g%nodes
      do k = g%start(i), g%start(i + 1) - 1
        bandwidth = max(bandwidth, abs(place(i) - place(g%next(k))))
      end do
    end do
  end function bandwidth
end module graphs

program mesh_order
  use graphs
  implicit none
  integer, parameter :: m = 90, nodes = m*m
  integer :: triangles(3, 2*(m - 1)**2), label(nodes), place(nodes), same(nodes), i, j, t, r, x, k, before, after, total
  type(graph) :: g
  total = 0
  before = 0
  after = 0
  same = [(i, i=1, nodes)]
  do r = 1, 48
    label = same
    x = r
    do i = nodes, 2, -1
      x = mod(x*137 + 187, 65536)
      k = mod(x, i) + 1
      t = label(i)
      label(i) = label(k)
      label(k) = t
    end do
    t = 0
    do j = 1, m - 1
      do i = 1, m - 1
        k = i + (j - 1)*m
        triangles(:, t + 1) = label([k, k + 1, k + m])
        triangles(:, t + 2) = label([k + 1, k + m + 1, k + m])
        t = t + 2
      end do
    end do
    call connect(triangles, nodes, g)
    before = before + bandwidth(g, same)
    call order_nodes(g, place)
    after = after + bandwidth(g, place)
    total = total + colours(g)
  end do
  print '(4i10)', size(g%next), before, after, total
end program mesh_order
