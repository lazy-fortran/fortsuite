program p
  implicit none
  call s(null())
contains
  subroutine s(f)
    interface
      subroutine f()
      end subroutine
    end interface
    optional :: f
    print *, present(f)
  end subroutine
end program
