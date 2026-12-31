! Copyright (C) 2026 Research Applications Laboratory, National Center for Atmospheric Research, University Corporation for Atmospheric Research
! Created by Maria Frediani (frediani@ucar.edu) on 2026-12-31.
!#---------------
  module lfn_diagnostics_mod

    use netcdf_mod, only : Add_netcdf_var_mpi, NF90_FILL_FLOAT

    implicit none
    private
    public :: lfn_diag_t

    ! Transient snapshots on the fire grid. Propagation and reinitialization
    ! provide values at different stages. None of these fields drives the PDE.
    type :: lfn_diag_t
      logical :: enabled = .false.
      real, dimension(:, :), allocatable :: grad_norm_ls ! propagation-stage level-set gradient norm
      real, dimension(:, :), allocatable :: grad_norm_reinit ! reinitialization-stage level-set gradient norm
      real, dimension(:, :), allocatable :: lfn_pre_reinit ! level-set field before reinitialization
      real, dimension(:, :), allocatable :: lfn_post_reinit ! level-set field after reinitialization
      real, dimension(:, :), allocatable :: rs_interface_mask ! frozen Russo-Smereka interface ring used for pinning
      real, dimension(:, :), allocatable :: rs_distance ! frozen subcell Russo-Smereka distance on the pinned ring
    contains
      procedure :: Allocate_vars => Allocate_lfn_diag_vars
      procedure :: Write_history
    end type lfn_diag_t

  contains

    !#---------------
    ! Keep memory bounds for stencil indexing. Gradients are unavailable
    ! before the first corresponding stage, including when the PDE is off.
    subroutine Allocate_lfn_diag_vars (this, ifms, ifme, jfms, jfme)

      implicit none

      class (lfn_diag_t), intent (in out) :: this
      integer, intent (in) :: ifms, ifme, jfms, jfme


      if (.not. this%enabled) return

      allocate (this%grad_norm_ls(ifms:ifme, jfms:jfme))
      allocate (this%grad_norm_reinit(ifms:ifme, jfms:jfme))
      allocate (this%lfn_pre_reinit(ifms:ifme, jfms:jfme))
      allocate (this%lfn_post_reinit(ifms:ifme, jfms:jfme))
      allocate (this%rs_interface_mask(ifms:ifme, jfms:jfme))
      allocate (this%rs_distance(ifms:ifme, jfms:jfme))

      this%grad_norm_ls = NF90_FILL_FLOAT
      this%grad_norm_reinit = NF90_FILL_FLOAT
      this%lfn_pre_reinit = 0.0
      this%lfn_post_reinit = 0.0
      this%rs_interface_mask = 0.0
      this%rs_distance = 0.0

    end subroutine Allocate_lfn_diag_vars

    !#---------------
    ! Write only owned cells to the domain history on the fire communicator.
    ! The numerical RS workspace has already gone out of scope at this point.
    subroutine Write_history (this, file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe)

      implicit none

      class (lfn_diag_t), intent (in) :: this
      character (len = *), intent (in) :: file_output
      integer, intent (in) :: comm, nx, ny, ifps, ifpe, jfps, jfpe

      if (.not. this%enabled) return
      call Add_netcdf_var_mpi (file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          'grad_norm_ls', this%grad_norm_ls(ifps:ifpe, jfps:jfpe), NF90_FILL_FLOAT, '1', &
          'level-set gradient norm used during propagation')

      call Add_netcdf_var_mpi (file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          'grad_norm_reinit', this%grad_norm_reinit(ifps:ifpe, jfps:jfpe), NF90_FILL_FLOAT, '1', &
          'level-set gradient norm used during reinitialization')

      call Add_netcdf_var_mpi (file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          'lfn_pre_reinit_dbg', this%lfn_pre_reinit(ifps:ifpe, jfps:jfpe))

      call Add_netcdf_var_mpi (file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          'lfn_post_reinit_dbg', this%lfn_post_reinit(ifps:ifpe, jfps:jfpe))

      call Add_netcdf_var_mpi (file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          'rs_interface_mask', this%rs_interface_mask(ifps:ifpe, jfps:jfpe))

      call Add_netcdf_var_mpi (file_output, comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          'rs_distance_dbg', this%rs_distance(ifps:ifpe, jfps:jfpe))

    end subroutine Write_history

  end module lfn_diagnostics_mod
