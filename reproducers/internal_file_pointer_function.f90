program p
  character(8), target :: c = ' '
  write (f(), '(i3)') 42
  print *, c
contains
  function f()
    character(8), pointer :: f
    f => c
  end function
end program
