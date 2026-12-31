subroutine s(f, x)
  implicit none
  interface
    function f(a) result(r)
      integer :: a(:)
      integer :: r(size(a))
    end function
  end interface
  type t
    procedure(f), nopass, pointer :: p
  end type
  type(t) :: v
  integer :: x(3)
  v%p => f
  x = v%p(x)
end subroutine
program p
  implicit none
  integer :: x(3) = [1, 2, 3]
  interface
    subroutine s(f, x)
      interface
        function f(a) result(r)
          integer :: a(:)
          integer :: r(size(a))
        end function
      end interface
      integer :: x(3)
    end subroutine
  end interface
  call s(g, x)
  print *, x
contains
  function g(a) result(r)
    integer :: a(:)
    integer :: r(size(a))
    r = 2*a
  end function
end program
