program p
  implicit none
  type t
    procedure(len), pointer, nopass :: q
  end type
  type(t) :: x
  x%q => len
  print *, x%q('test')
end program
