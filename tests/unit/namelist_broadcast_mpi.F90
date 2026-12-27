program namelist_broadcast_mpi

  ! Broadcast the fuel-moisture option using a communicator with reversed rank
  ! order, so its root differs from MPI_COMM_WORLD rank zero. Check that every
  ! rank receives the value supplied by the requested communicator's root.
  ! Distinct herbaceous and woody moisture sentinels also detect an omitted
  ! SB40 broadcast or accidental aliasing of its two live moisture controls.

  use mpi
  use namelist_mod, only : namelist_t

  implicit none

  integer, parameter :: FMC_SENTINEL = 41729
  type (namelist_t) :: config
  integer :: ierr, local_comm, local_rank, world_rank, world_size


  call MPI_Init (ierr)
  if (ierr /= MPI_SUCCESS) error stop 'MPI_Init failed'
  call MPI_Comm_rank (MPI_COMM_WORLD, world_rank, ierr)
  call MPI_Comm_size (MPI_COMM_WORLD, world_size, ierr)

  call MPI_Comm_split (MPI_COMM_WORLD, 0, world_size - world_rank, local_comm, ierr)
  if (ierr /= MPI_SUCCESS) error stop 'MPI_Comm_split failed'
  call MPI_Comm_rank (local_comm, local_rank, ierr)

  config%fmc_opt = -1
  config%fuelmc_g_live = -1.0
  config%fuelmc_g_woody = -1.0
  if (local_rank == 0) then
    ! Vary all new controls on the non-world root. An omitted broadcast
    ! could make ranks take different branches around halo exchanges.
    config%fire_upwinding = 4
    config%fire_upwinding_reinit = 5
    config%lfn_diag = 1
    config%use_active_front = .true.
    config%active_front_band_ngp = 3
    config%reinit_rs_buffer_ngp = 2
    config%reinit_pseudot_rate = 1.25
    config%reinit_pseudot_cfl = 0.25
    config%fast_dist_reinit_at_startup = .true.
    config%ros_cap_value = 3.5
    config%rothermel_wind_speed_cap = 18.0
    config%fmc_opt = FMC_SENTINEL
    config%fuelmc_g_live = 0.75
    config%fuelmc_g_woody = 0.90
  end if
  call config%Broadcast_nml (local_comm)

  if (config%fire_upwinding /= 4 .or. config%fire_upwinding_reinit /= 5 .or. &
      config%reinit_rs_buffer_ngp /= 2 .or. config%reinit_pseudot_rate /= 1.25 .or. &
      config%reinit_pseudot_cfl /= 0.25 .or. .not. config%fast_dist_reinit_at_startup) &
      error stop 'level-set options differ across ranks'
  if (config%lfn_diag /= 1 .or. .not. config%use_active_front .or. config%active_front_band_ngp /= 3) &
      error stop 'diagnostic options differ across ranks'
  if (config%ros_cap_value /= 3.5 .or. config%rothermel_wind_speed_cap /= 18.0) &
      error stop 'spread limits differ across ranks'
  if (config%fmc_opt /= FMC_SENTINEL) error stop 'fmc_opt was not broadcast on the supplied communicator'
  if (config%fuelmc_g_live /= 0.75) error stop 'herbaceous moisture was not broadcast'
  if (config%fuelmc_g_woody /= 0.90) error stop 'woody moisture was not broadcast'
  if (local_rank == 0 .and. world_rank == 0) error stop 'split-communicator root unexpectedly equals world rank zero'

  call MPI_Comm_free (local_comm, ierr)
  call MPI_Finalize (ierr)

end program namelist_broadcast_mpi
