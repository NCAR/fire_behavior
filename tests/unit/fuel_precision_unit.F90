program fuel_precision_unit

  ! Evaluate a uniformly burning cell against analytical exponential decay.
  ! Check that double-precision storage preserves small consumption increments,
  ! that accumulated consumption matches the loss of remaining fuel, and that
  ! an unignited cell consumes no fuel. Then hold consumption fixed to
  ! isolate the moisture dependence of sensible and latent heat release.

  use, intrinsic :: iso_fortran_env, only : REAL64
  use fuel_anderson_mod, only : fuel_anderson_t
  use state_mod, only : state_fire_t
  use level_set_mod, only : Calc_fuel_left
  use fire_physics_mod, only : Calc_fire_fluxes
#ifdef DM_PARALLEL
  use mpi
#endif

  implicit none

  type(state_fire_t) :: grid
  real, parameter :: dt = 0.25
  real :: fire_area_change_rate(5,5)
  real :: lfn(5,5), tign(5,5), fuel_time(5,5), fire_area(5,5), time_now
  real(REAL64) :: expected_remaining, expected_burnt, previous_remaining, burnt_sum
  integer :: step, ierr

#ifdef DM_PARALLEL
  call MPI_Init(ierr)
#endif

  allocate(grid%fuel_frac(5,5), grid%fuel_frac_burnt_dt(5,5))
  if (storage_size(grid%fuel_frac) /= 64) error stop 'remaining fuel storage lost precision'
  if (storage_size(grid%fuel_frac_burnt_dt) /= 64) error stop 'consumed fuel storage lost precision'

  ! A uniformly burning stencil has an analytical exponential decay.
  ! Its tiny increments expose rounding of fractions near one, without any
  ! wind, projection, perimeter geometry, or MPI decomposition difference.
  ! A full cell can lose dry mass with zero change in burned area.
  fire_area = 1.0
  lfn = -1.0
  tign = 0.0
  fuel_time = 1000000.0
  grid%fuel_frac = 1.0_REAL64
  previous_remaining = 1.0_REAL64
  burnt_sum = 0.0_REAL64
  do step = 1, 4
    time_now = dt * step
    call Calc_fuel_left(1,5,1,5,3,3,3,3,3,3,3,3,lfn,tign,fuel_time,time_now, &
        dt,grid%fuel_frac,fire_area,fire_area_change_rate,grid%fuel_frac_burnt_dt)
    expected_remaining = exp(-real(time_now, REAL64) / 1000000.0_REAL64)
    expected_burnt = previous_remaining - expected_remaining
    if (abs(grid%fuel_frac_burnt_dt(3,3) - expected_burnt) > 1.0e-8_REAL64 * expected_burnt) &
        error stop 'small fuel-consumption increment lost precision'
    if (abs(grid%fuel_frac(3,3) - expected_remaining) > 1.0e-14_REAL64) &
        error stop 'remaining fuel differs from exponential decay'
    if (fire_area(3,3) /= 1.0) error stop 'uniformly burning cell lost its area'
    if (fire_area_change_rate(3,3) /= 0.0) error stop "fully burning cell changed area"
    burnt_sum = burnt_sum + grid%fuel_frac_burnt_dt(3,3)
    previous_remaining = expected_remaining
  end do
  if (abs(burnt_sum - (1.0_REAL64 - grid%fuel_frac(3,3))) > 1.0e-14_REAL64) &
      error stop 'consumed and remaining fuel are inconsistent'

  !#---------------
  ! Vary the previous geometric fraction while holding the present stencil
  ! uniform. A quarter-cell change in 0.25 s gives a signed rate of 1 s-1.
  ! Reset fuel independently because the diagnostic measures geometry.
  fire_area = 0.75
  grid%fuel_frac = 1.0_REAL64
  call Calc_fuel_left (1,5,1,5,3,3,3,3,3,3,3,3,lfn,tign,fuel_time,time_now, &
      dt,grid%fuel_frac,fire_area,fire_area_change_rate,grid%fuel_frac_burnt_dt)
  if (fire_area_change_rate(3,3) /= 1.0) error stop 'positive fire area rate differs'

  ! The same routine must leave unignited fuel exactly intact.
  fire_area = 0.25
  lfn = 1.0
  grid%fuel_frac = 1.0_REAL64
  call Calc_fuel_left(1,5,1,5,3,3,3,3,3,3,3,3,lfn,tign,fuel_time,time_now, &
      dt,grid%fuel_frac,fire_area,fire_area_change_rate,grid%fuel_frac_burnt_dt)
  if (grid%fuel_frac(3,3) /= 1.0_REAL64 .or. grid%fuel_frac_burnt_dt(3,3) /= 0.0_REAL64) &
      error stop 'unignited cell consumed fuel'
  if (fire_area_change_rate(3,3) /= -1.0) error stop 'negative fire area rate differs'

  !-------------------------------------------------------------------------------
  ! Two cells each consume 0.25 kg dry fuel per square metre over 2 s.
  ! Both release 0.125 * 17.433 MJ m-2 s-1 of sensible heat. Combustion
  ! supplies 0.56 kg water per kg dry fuel, with another 0.10 kg from the
  ! moist cell. At 2.5 MJ per kg water the latent fluxes differ by 31250 W m-2.
  ! A third cell has zero loading and must release no heat.
  !-------------------------------------------------------------------------------
  Check_dry_mass: block
    real :: load(3,1), sensible(3,1), latent(3,1)
    real(REAL64) :: consumed_fraction(3,1)
    real, parameter :: expected_latent(2) = [175000.0, 206250.0]

    allocate (fuel_anderson_t :: grid%fuels)
    allocate (grid%fmc_g(3,1), grid%fuel_index(3,1))
    grid%fuel_index = 1
    grid%fmc_g(:,1) = [0.0, 0.10, 0.10]
    load(:,1) = [1.0, 1.0, 0.0]
    consumed_fraction = 0.25_REAL64
    call Calc_fire_fluxes (2.0, grid%fuels, 1, 3, 1, 1, 1, 3, 1, 1, grid%fuel_index, grid%fmc_g, &
        load, consumed_fraction, sensible, latent)

    if (any(sensible(1:2,1) /= 2179125.0)) error stop 'sensible heat differs at fixed dry consumption'
    ! Allow rounding in the default-real sum of the two water contributions.
    if (.not. all(abs(latent(1:2,1) - expected_latent) <= 2.0 * spacing(expected_latent))) &
        error stop 'latent heat differs from fuel and combustion water release'
    if (sensible(3,1) /= 0.0 .or. latent(3,1) /= 0.0) error stop 'zero fuel load released heat'
  end block Check_dry_mass

  print *, 'fuel precision checks passed'
#ifdef DM_PARALLEL
  call MPI_Finalize(ierr)
#endif

end program fuel_precision_unit
