program p
  implicit none
  associate (a => f())
    print *, a(4:7)
  end associate
contains
  function f()
    character(10) :: f
    f = 'xxxpassxxx'
  end function
end program
