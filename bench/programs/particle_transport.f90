! Particles through a slab by random numbers: free paths, scattering, absorption, and a tally
module random_numbers
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  integer(int64) :: state = 20261230_int64
contains
  function uniform() result(r)
    real(dp) :: r
    state = iand(state*25214903917_int64 + 11, 281474976710655_int64)
    r = real(ishft(state, -16), dp)/4294967296.0_dp
  end function uniform
end module random_numbers

program particle_transport
  use random_numbers
  implicit none
  integer, parameter :: histories = 160000, cells = 50
  real(dp), parameter :: thickness = 5.0_dp, absorbed_share(2) = [0.3_dp, 0.1_dp], sigma(2) = [1.0_dp, 2.5_dp]
  real(dp) :: flux(cells), x, direction, weight, path, new, leaked, returned
  integer :: h, m, cell, collisions
  flux = 0
  leaked = 0
  returned = 0
  collisions = 0
  do h = 1, histories
    x = 0
    direction = sqrt(uniform())
    weight = 1
    do
      m = 1
      if (x > 2 .and. x < 3) m = 2
      path = -log(1 - uniform())/sigma(m)
      new = x + direction*path
      if (new >= thickness) then
        leaked = leaked + weight
        exit
      else if (new <= 0) then
        returned = returned + weight
        exit
      end if
      x = new
      collisions = collisions + 1
      cell = min(int(x/thickness*cells) + 1, cells)
      flux(cell) = flux(cell) + weight/sigma(m)
      weight = weight*(1 - absorbed_share(m))
      if (weight < 0.05_dp) then
        if (uniform() < 0.5_dp) exit
        weight = 2*weight
      end if
      direction = 2*uniform() - 1
    end do
  end do
  print '(3es16.7, i10)', leaked/histories, returned/histories, sum(flux)/histories, collisions
end program particle_transport
