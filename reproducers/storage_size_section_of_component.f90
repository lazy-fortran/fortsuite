program p
  implicit none
  type t
    integer :: i
  end type
  type c
    class(t), pointer :: q(:,:) => null()
  end type
  type(c) :: x
  allocate (x%q(2,3))
  print *, storage_size(x%q(1,:)), sizeof(x%q(1,:))
end program
