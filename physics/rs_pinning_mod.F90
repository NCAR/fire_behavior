! Copyright (C) 2026 Research Applications Laboratory, National Center for Atmospheric Research, University Corporation for Atmospheric Research
! Created by Maria Frediani (frediani@ucar.edu) on 2026-12-31.
!#---------------
  module rs_pinning_mod

    use lfn_diagnostics_mod, only : lfn_diag_t
#ifdef DM_PARALLEL
    use mpi_mod, only : Do_halo_exchange_with_corners
#endif
    use stderrout_mod, only : Print_message

    implicit none
    private
    public :: rs_pinning_t, REINIT_RS

    integer, parameter :: REINIT_RS = 5

    ! One domain and one PDE solve. These arrays retain the entering geometry
    ! for every pseudo-time iteration and RK stage, independent of history I/O.
    type :: rs_pinning_t
      private
      logical, allocatable :: mask(:, :)
      integer, allocatable :: initial_sign(:, :)
      real, allocatable :: distance(:, :)   ! absolute subcell distance [m]
    contains
      procedure, public :: Initialize
      procedure, public :: Calc_tendency
    end type rs_pinning_t

  contains

    !#---------------
    ! phi is the entering level set [m] with exchanged face halos and physical
    ! boundary extrapolation. Compute on the owned patch before tile work.
    ! The buffer uses corner exchanges, with one exchange per added layer.
    subroutine Initialize (this, phi, ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, dx, dy, comm, width, diagnostics)

      implicit none

      class (rs_pinning_t), intent (out) :: this
      integer, intent (in) :: ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, comm, width
      real, intent (in) :: phi(ifms:ifme, jfms:jfme), dx, dy
      type (lfn_diag_t), intent (in out) :: diagnostics

      allocate (this%mask(ifms:ifme, jfms:jfme), this%distance(ifms:ifme, jfms:jfme), &
          this%initial_sign(ifms:ifme, jfms:jfme))
      call Compute_rs_interface_mask_and_distance (phi, this%mask, this%distance, this%initial_sign, &
          ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, dx, dy)
      if (width > 0) call Expand_rs_ring (ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, &
          comm, width, phi, this%mask, this%distance)
      if (diagnostics%enabled) then
        diagnostics%rs_interface_mask = merge (1.0, 0.0, this%mask)
        diagnostics%rs_distance = this%distance
      end if

    end subroutine Initialize

    !#---------------
    ! Return the dimensionless pseudo-time tendency at an owned cell.
    ! On the frozen ring relax toward the subcell distance. Off the ring
    ! retain the usual signed-distance PDE with its smoothed entering sign.
    pure function Calc_tendency (this, i, j, phi, dx, smooth_sign, grad) result (return_value)

      implicit none

      class (rs_pinning_t), intent (in) :: this
      integer, intent (in) :: i, j
      real, intent (in) :: phi, dx, smooth_sign, grad

      real :: return_value

      if (this%mask(i, j)) then
        return_value = -real (this%initial_sign(i, j)) * (abs (phi) - this%distance(i, j)) / dx
      else
        return_value = smooth_sign * (1.0 - grad)
      end if

    end function Calc_tendency

    !#---------------
    ! Freeze the Russo-Smereka ring on the entering field. A sign change
    ! across a face pins both cells. Scale the subcell distance [m] with
    ! the steepest local gradient to limit overshoot at sharp corners.
    !#---------------
    subroutine Compute_rs_interface_mask_and_distance (phi0, mask, D, s, ifms, ifme, jfms, jfme, &
        ifps, ifpe, jfps, jfpe, dx, dy)

      implicit none

      integer, intent (in) :: ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe
      real, intent (in) :: dx, dy
      real, dimension(ifms:ifme, jfms:jfme), intent (in) :: phi0
      logical, dimension(ifms:ifme, jfms:jfme), intent (out) :: mask
      real, dimension(ifms:ifme, jfms:jfme), intent (out) :: D
      integer, dimension(ifms:ifme, jfms:jfme), intent (out) :: s

      integer :: i, j, fallback_count
      real :: denom_floor_grad, distance_cap, grad0, grad0_x, grad0_y, grad_c, grad_xm, grad_xp, &
          grad_ym, grad_yp, phi0_c, tiny_lfn
      logical :: has_opposite
      character (len = 256) :: msg


      distance_cap = 1.5 * max (dx, dy)
      tiny_lfn = 1.0e-12 * max (dx, dy)
      denom_floor_grad = 1.0e-10
      mask = .false.
      D = 0.0
      s = 0
      fallback_count = 0

      do j = jfps - 1, jfpe + 1
        do i = ifps - 1, ifpe + 1
          if (phi0(i, j) > tiny_lfn) then
            s(i, j) = 1
          else if (phi0(i, j) < -tiny_lfn) then
            s(i, j) = -1
          else
            s(i, j) = 0
          end if
        end do
      end do

      do j = jfps, jfpe
        do i = ifps, ifpe
          phi0_c = phi0(i, j)
          if (s(i, j) == 0) then
            mask(i, j) = .true.
            D(i, j) = 0.0
            cycle
          end if

          has_opposite = .false.
          if (s(i - 1, j) == -s(i, j)) has_opposite = .true.
          if (s(i + 1, j) == -s(i, j)) has_opposite = .true.
          if (s(i, j - 1) == -s(i, j)) has_opposite = .true.
          if (s(i, j + 1) == -s(i, j)) has_opposite = .true.
          if (.not. has_opposite) cycle

          mask(i, j) = .true.
          if (i > ifms .and. i < ifme) then
            grad0_x = (phi0(i + 1, j) - phi0(i - 1, j)) / (2.0 * dx)
          else if (i == ifms) then
            grad0_x = (phi0(i + 1, j) - phi0(i, j)) / dx
          else
            grad0_x = (phi0(i, j) - phi0(i - 1, j)) / dx
          end if

          if (j > jfms .and. j < jfme) then
            grad0_y = (phi0(i, j + 1) - phi0(i, j - 1)) / (2.0 * dy)
          else if (j == jfms) then
            grad0_y = (phi0(i, j + 1) - phi0(i, j)) / dy
          else
            grad0_y = (phi0(i, j) - phi0(i, j - 1)) / dy
          end if

          grad_c = sqrt (grad0_x * grad0_x + grad0_y * grad0_y)
          grad_xm = abs (phi0(i, j) - phi0(i - 1, j)) / dx
          grad_xp = abs (phi0(i + 1, j) - phi0(i, j)) / dx
          grad_ym = abs (phi0(i, j) - phi0(i, j - 1)) / dy
          grad_yp = abs (phi0(i, j + 1) - phi0(i, j)) / dy
          grad0 = max (grad_c, grad_xm, grad_xp, grad_ym, grad_yp)
          if (grad0 > denom_floor_grad) then
            D(i, j) = min (abs (phi0_c) / grad0, distance_cap)
          else
            D(i, j) = abs (phi0_c)
            fallback_count = fallback_count + 1
          end if
        end do
      end do

      if (fallback_count > 0) then
        write (msg, '(a, i0)') 'Compute_rs_interface_mask_and_distance used defensive D_rs fallback for cells=', &
            fallback_count
        call Print_message (trim (msg))
      end if

    end subroutine Compute_rs_interface_mask_and_distance

    !#---------------

    ! Expand by one eight-neighbor shell per pass. Only membership crosses
    ! rank boundaries. A new cell keeps its own sign and entering distance.
    ! The sign was computed on the entire patch during ring construction.
    subroutine Expand_rs_ring (ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, cart_comm, width, &
        phi, pinned, distance)

      implicit none

      integer, intent (in) :: ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, cart_comm, width
      real, intent (in) :: phi(ifms:ifme, jfms:jfme)
      logical, intent (in out) :: pinned(ifms:ifme, jfms:jfme)
      real, intent (in out) :: distance(ifms:ifme, jfms:jfme)

      real, allocatable :: previous(:, :)
      integer :: i, j, layer


      allocate (previous(ifms:ifme, jfms:jfme))
      do layer = 1, width
        previous = merge (1.0, 0.0, pinned)
#ifdef DM_PARALLEL
        call Do_halo_exchange_with_corners (previous, ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, 1, cart_comm)
#endif
        do j = jfps, jfpe
          do i = ifps, ifpe
            if (pinned(i, j)) cycle
            if (.not. any (previous(i-1:i+1, j-1:j+1) > 0.5)) cycle
            pinned(i, j) = .true.
            distance(i, j) = abs (phi(i, j))
          end do
        end do
      end do

    end subroutine Expand_rs_ring

  end module rs_pinning_mod
