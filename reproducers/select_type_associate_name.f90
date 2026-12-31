program p
  implicit none
  type t
    character(10) :: c = 'xxabcdxxxx'
  end type
  associate (a => f())
    select type (a)
    class is (t)
      print *, a(1)%c(3:6)
    end select
  end associate
contains
  function f()
    class(t), pointer :: f(:)
    allocate (f(1))
  end function
end program
