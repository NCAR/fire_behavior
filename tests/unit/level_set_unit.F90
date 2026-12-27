program level_set_unit

  ! A small Cartesian patch separates subcell pinning, topological
  ! connectivity and spread limits from atmospheric interpolation.
#ifdef DM_PARALLEL
  ! Match the integer communicator interface in state_mod. Cray MPI
  ! supplies MPI_Cart_create as an external in this Fortran binding.
  use mpi
#endif

  use level_set_mod, only : Compute_active_front_masks, Expand_diagnostic_band, Reinit_level_set
  use ros_wrffire_mod, only : ros_wrffire_t
  use state_mod, only : lfn_diag_t, N_POINTS_IN_HALO

  implicit none

  integer, parameter :: N = 32, LO = 1 - N_POINTS_IN_HALO, HI = N + N_POINTS_IN_HALO
  integer, parameter :: BARRIER = 41
  integer :: cart_comm, i
  integer :: rows(LO:HI, LO:HI)
  real, dimension(LO:HI, LO:HI) :: phi, active, trapped, band, area_rate
  real, dimension(LO:HI, LO:HI) :: prior, stage, s0, s1, s2, s3, tign
  type (lfn_diag_t) :: diagnostics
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
  ! A positive pocket in a burned square has no four-neighbor path to the
  ! exterior. Opening a channel of burnable cells must change its classification.
  ! A nonburnable row blocks the channel even when its level set is positive.
  !#---------------
  rows = 1
  phi = 1.0
  phi(10:22, 10:22) = -1.0
  phi(16, 10:16) = 1.0
  rows(16, 12) = BARRIER
  call Diagnose_front ()
  if (active(10, 10) /= 1.0 .or. trapped(16, 17) /= 1.0) error stop 'exterior or pocket misclassified'
  if (active(16, 17) /= 0.0 .or. band(16, 12) /= 0.0) error stop 'front crossed a barrier'
  rows(16, 12) = 1
  call Diagnose_front ()
  if (active(16, 17) /= 1.0 .or. trapped(16, 17) /= 0.0) error stop 'open channel disconnected'

  ! An area change on a nonburnable row is a valid subcell seed. A second
  ! barrier next to it must remain outside the single added shell.
  area_rate = 0.0
  area_rate(16, 16) = -0.25
  rows(16:17, 16) = BARRIER
  call Expand_diagnostic_band (LO, HI, LO, HI, 1, N, 1, N, 2, cart_comm, area_rate, rows, BARRIER, band)
  if (sum (band(1:N, 1:N)) /= 4.0 .or. band(16, 16) /= 1.0 .or. band(17, 16) /= 0.0) &
      error stop 'area-change seed or shell incorrect'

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

  subroutine Diagnose_front ()

    implicit none

    call Compute_active_front_masks (LO, HI, LO, HI, 1, N, 1, N, 1, N, 1, N, 2, cart_comm, &
        phi, rows, BARRIER, active, trapped, band)

  end subroutine Diagnose_front

  real function Wind_spread (wind) result (return_value)

    implicit none

    real, intent (in) :: wind

    return_value = spread%Calc_ros (1, 1, 1, 1, 1, 1, 1.0, 0.0, wind, 0.0, 0.0, 0.0)

  end function Wind_spread

end program level_set_unit
