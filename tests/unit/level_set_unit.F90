program level_set_unit

  ! A small Cartesian patch separates subcell pinning and spread limits from atmospheric interpolation.
#ifdef DM_PARALLEL
  ! Match the integer communicator interface in state_mod. Cray MPI
  ! supplies MPI_Cart_create as an external in this Fortran binding.
  use mpi
#endif

  use level_set_mod, only : Reinit_level_set
  use ros_wrffire_mod, only : ros_wrffire_t
  use lfn_diagnostics_mod, only : lfn_diag_t
  use state_mod, only : N_POINTS_IN_HALO

  implicit none

  integer, parameter :: N = 32, LO = 1 - N_POINTS_IN_HALO, HI = N + N_POINTS_IN_HALO
  integer :: cart_comm, i
  real, dimension(LO:HI, LO:HI) :: phi, with_diagnostics
  real, dimension(LO:HI, LO:HI) :: prior, stage, s0, s1, s2, s3, tign
  type (lfn_diag_t) :: diagnostics, disabled
  type (ros_wrffire_t) :: spread
  real :: capped, unlimited
#ifdef DM_PARALLEL
  integer :: ierr, provided

  call MPI_Init_thread (MPI_THREAD_FUNNELED, provided, ierr)
  if (ierr /= MPI_SUCCESS .or. provided < MPI_THREAD_FUNNELED) error stop 'MPI threading unavailable'
  call MPI_Cart_create (MPI_COMM_SELF, 2, [1, 1], [.false., .false.], .false., cart_comm, ierr)
  if (ierr /= MPI_SUCCESS) error stop 'cannot create the single-patch communicator'
#else
  cart_comm = 0
#endif

  !#---------------
  ! An inclined level set with slope two crosses halfway between columns.
  ! With 1 m spacing the two pinned distances are 0.5 m. The extra shell
  ! freezes its own entering |phi| of 3 m. The same stencil spans two tiles.
  !#---------------
  do i = LO, HI
    phi(i, :) = 2.0 * (real (i) - 16.5)
  end do
  prior = phi
  tign = 0.0
  diagnostics%enabled = .true.
  call diagnostics%Allocate_vars (LO, HI, LO, HI)
  call Reinit_level_set (2, [1, 17], [16, N], [1, 1], [N, N], LO, HI, LO, HI, &
      1, N, 1, N, 0.0, 1.0, 1.0, 1.0, 5, 2, 4, prior, stage, s0, s1, s2, s3, phi, tign, &
      cart_comm, 1, N, 1, N, 0.0001, 0.2, 0.5, 1, diagnostics)
  if (any (diagnostics%rs_distance(16:17, 16) /= 0.5)) error stop 'subcell distance incorrect'
  if (diagnostics%rs_distance(15, 16) /= 3.0 .or. diagnostics%rs_interface_mask(14, 16) /= 0.0) &
      error stop 'pinning buffer expanded too far'
  if (phi(16, 16) /= prior(16, 16) .or. phi(17, 16) >= prior(17, 16)) error stop 'signed no-retreat rule failed'

  !#---------------
  ! Repeat the same solve without diagnostic storage. A dependency on
  ! optional snapshots would change physical values or read unallocated data.
  with_diagnostics = phi
  phi = prior
  call Reinit_level_set (2, [1, 17], [16, N], [1, 1], [N, N], LO, HI, LO, HI, &
      1, N, 1, N, 0.0, 1.0, 1.0, 1.0, 5, 2, 4, prior, stage, s0, s1, s2, s3, phi, tign, &
      cart_comm, 1, N, 1, N, 0.0001, 0.2, 0.5, 1, disabled)
  if (any (phi(1:N, 1:N) /= with_diagnostics(1:N, 1:N))) error stop 'diagnostics changed pinning'

  !#---------------
  ! The wind limit bounds the Rothermel enhancement before the separate
  ! limit on combined spread. Disable each limit in isolation.
  !#---------------
  ! Use the production allocation. The directional slope calculation adds
  ! a small positive value even on level terrain and reads the packing ratio.
  call spread%Init (1, 1, 1, 1, 0.75, 0.60, 0.10)
  spread%betafl = 0.01
  spread%ischap = 0.0
  spread%r_0 = 100.0
  spread%bbb = 1.0
  spread%phiwc = 0.001
  spread%ros_cap_value = 0.0
  spread%rothermel_wind_speed_cap = 2.0
  capped = Wind_spread (10.0)
  if (capped /= Wind_spread (2.0)) error stop 'wind limit ignored'
  spread%rothermel_wind_speed_cap = 0.0
  unlimited = Wind_spread (10.0)
  if (unlimited <= capped) error stop 'wind enhancement remained capped'
  spread%ros_cap_value = 0.2
  if (Wind_spread (10.0) /= 0.2) error stop 'final spread cap ignored'

#ifdef DM_PARALLEL
  call MPI_Comm_free (cart_comm, ierr)
  call MPI_Finalize (ierr)
#endif
  print *, 'level-set checks passed'

contains

  real function Wind_spread (wind) result (return_value)

    implicit none

    real, intent (in) :: wind

    return_value = spread%Calc_ros (1, 1, 1, 1, 1, 1, 1.0, 0.0, wind, 0.0, 0.0, 0.0)

  end function Wind_spread

end program level_set_unit
