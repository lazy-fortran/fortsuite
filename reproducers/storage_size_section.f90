program p
  class(*), pointer :: p1(:,:)
  allocate (integer :: p1(2,3))
  print *, storage_size(p1(:,2:))
end program
