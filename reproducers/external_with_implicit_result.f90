program p
  interface
    function f() result(r)
    end function
  end interface
  call s(f)
contains
  subroutine s(g)
    external :: g
    print *, g()
  end subroutine
end program
function f() result(r)
  r = 2.0
end function
