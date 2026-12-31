! Copyright (C) 2026 Research Applications Laboratory, National Center for Atmospheric Research, University Corporation for Atmospheric Research
! Created by Maria Frediani (frediani@ucar.edu) on 2026-12-31.
!#---------------
  submodule (state_mod) state_perimeter_submod

    use level_set_mod, only : Reinit_level_set_fast_dist
#ifdef DM_PARALLEL
    use mpi_mod, only : Do_halo_exchange_with_corners
#endif

    implicit none

  contains

    !#---------------
    ! Install the observed geometry on owned cells at the aligned activation
    ! time [s]. The saved flag prevents a second sweep after a restart.
    ! This submodule uses the solver without making the parent depend on it.
    module procedure Ignite_fire_perimeter

      implicit none

      integer, parameter :: FAST_SWEEPING = 1

      if (this%fire_perimeter_ignited) return

      this%lfn(this%ifps:this%ifpe, this%jfps:this%jfpe) = &
          this%lfn_hist(this%ifps:this%ifpe, this%jfps:this%jfpe)
      where (this%lfn(this%ifps:this%ifpe, this%jfps:this%jfpe) <= 0.0)
        this%tign_g(this%ifps:this%ifpe, this%jfps:this%jfpe) = activation_time
      end where
      this%fire_perimeter_ignited = .true.

      ! Reconstruct distances [m] only. Keep the supplied map and ignition
      ! times intact. The solver exchanges the input and prepares boundaries.
      if (.not. sweep_at_startup) return
      call Reinit_level_set_fast_dist (this%lfn_s0, this%lfn, this%i_start, this%i_end, this%j_start, this%j_end, &
          this%ifms, this%ifme, this%jfms, this%jfme, this%num_tiles, FAST_SWEEPING, this%dx, this%dy, &
          this%ifps, this%ifpe, this%jfps, this%jfpe, this%ifds, this%ifde, this%jfds, this%jfde, this%cart_comm)
#ifdef DM_PARALLEL
      call Do_halo_exchange_with_corners (this%lfn, this%ifms, this%ifme, this%jfms, this%jfme, &
          this%ifps, this%ifpe, this%jfps, this%jfpe, N_POINTS_IN_HALO, this%cart_comm)
#endif
      call Print_message ('Startup fast-distance reinit completed for real-perimeter initialization')

    end procedure Ignite_fire_perimeter

  end submodule state_perimeter_submod
