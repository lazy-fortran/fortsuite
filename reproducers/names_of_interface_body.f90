module m
  interface
    module function f(x) result(r)
      integer, parameter :: k = 4
      real(k), intent(in) :: x
      real(k) :: r
    end function
  end interface
end module
submodule (m) s
contains
  module procedure f
    r = x + k
  end procedure
end submodule
program p
  use m
  print *, f(1.0)
end program
