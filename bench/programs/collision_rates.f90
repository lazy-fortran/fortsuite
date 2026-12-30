! Slowing down and scattering of fast particles in a plasma of several species, averaged over their speeds
module collisions
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: species
    real(dp) :: mass, charge, density, temperature
  end type species
  real(dp), parameter :: root_pi = 1.7724538509055160_dp
contains
  elemental real(dp) function chandrasekhar(x)
    real(dp), intent(in) :: x
    if (x < 1.0e-2_dp) then
      chandrasekhar = 2*x/(3*root_pi)*(1 - 0.6_dp*x*x)
    else
      chandrasekhar = (erf(x) - 2*x/root_pi*exp(-x*x))/(2*x*x)
    end if
  end function chandrasekhar

  pure subroutine rates(test, background, v, slowing, scattering)
    type(species), intent(in) :: test, background(:)
    real(dp), intent(in) :: v
    real(dp), intent(out) :: slowing, scattering
    real(dp) :: x, g, strength, coulomb
    integer :: s
    slowing = 0
    scattering = 0
    do s = 1, size(background)
      x = v/sqrt(2*background(s)%temperature/background(s)%mass)
      coulomb = 17 - log(abs(test%charge*background(s)%charge)*sqrt(background(s)%density)/background(s)%temperature**1.5_dp)
      strength = background(s)%density*(test%charge*background(s)%charge)**2*coulomb/test%mass**2
      g = chandrasekhar(x)
      slowing = slowing + strength*(1 + test%mass/background(s)%mass)*2*x*x*g/v**3
      scattering = scattering + strength*(erf(x) - g)/v**3
    end do
  end subroutine rates
end module collisions

program collision_rates
  use collisions
  implicit none
  integer, parameter :: n = 400
  type(species) :: background(3), beam
  real(dp) :: v(n), weight(n), slowing(n), scattering(n), mean_slowing, mean_scattering, temperature
  integer :: i, k
  mean_slowing = 0
  mean_scattering = 0
  beam = species(2.0_dp, 1.0_dp, 0.01_dp, 50.0_dp)
  do k = 1, 1000
    temperature = 1 + 0.005_dp*k
    background(1) = species(1.0_dp/1836, -1.0_dp, 1.0_dp, temperature)
    background(2) = species(2.0_dp, 1.0_dp, 0.8_dp, 0.9_dp*temperature)
    background(3) = species(12.0_dp, 6.0_dp, 0.033_dp, 0.9_dp*temperature)
    do i = 1, n
      v(i) = 0.05_dp*i
      call rates(beam, background, v(i), slowing(i), scattering(i))
    end do
    weight = v**2*exp(-beam%mass*v**2/(2*beam%temperature))
    mean_slowing = mean_slowing + sum(weight*slowing)/sum(weight)
    mean_scattering = mean_scattering + sum(weight*scattering)/sum(weight)
  end do
  print '(2es20.10)', mean_slowing/1000, mean_scattering/1000
end program collision_rates
