  module fire_model_mod

    use fire_physics_mod, only: Calc_flame_length, Calc_fire_fluxes, Calc_smoke_emissions
    use level_set_mod, only: Calc_fuel_left, Update_ignition_times, Reinit_level_set, Prop_level_set, Extrapol_var_at_bdys, &
        Stop_if_close_to_bdy, Copy_lfnout_to_lfn, Reinit_level_set_fast_dist, Check_isolated_negative_lfn, &
        Compute_active_front_masks, Expand_diagnostic_band
    use ignition_line_mod, only : ignition_line_t
    use namelist_mod, only : namelist_t
    use ros_mod, only : ros_t
    use state_mod, only: state_fire_t, N_POINTS_IN_HALO
    use stderrout_mod, only : Print_message, Stop_simulation

#ifdef DM_PARALLEL
    use mpi_mod, only : Do_halo_exchange_with_corners
#endif

    private

    public :: Advance_fire_model

  contains

    subroutine Advance_fire_model (config_flags, grid)

      ! Purpose advance the fire from time_start to time_start + dt

      implicit none

      type (namelist_t), intent (in) :: config_flags
      type (state_fire_t), intent (in out) :: grid

      integer :: ij, ifds, ifde, jfds, jfde, ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme
      integer :: exact_active_front_calls
      logical :: do_fastdist, has_pre_reinit_mask, reinit_scheduled
      character (len = 128) :: msg
      real :: tbound, time_start, time_end, ignition_time
      logical, parameter :: DEBUG_LOCAL = .false.


      if (DEBUG_LOCAL) call Print_message ('Entering Advance_fire_model...')
      ifds = grid%ifds
      ifde = grid%ifde
      jfds = grid%jfds
      jfde = grid%jfde

      ifms = grid%ifms
      ifme = grid%ifme
      jfms = grid%jfms
      jfme = grid%jfme

      if (grid%itimestep < 1) call Stop_simulation ('Fire advance requires itimestep >= 1')
      ! Advance_state increments first, so itimestep indexes the interval end.
      ! Keep this counter for FMC and coupling; the first interval is [0,dt].
      time_start = (grid%itimestep - 1) * grid%dt
      ! Form the endpoint with the same multiplication used for ignition times
      ! and the driver clock, avoiding a differently rounded time_start + dt.
      time_end = grid%itimestep * grid%dt

      do_fastdist = config_flags%fast_dist_reinit_opt > 0 .and. grid%itimestep > 0 .and. &
          mod (grid%itimestep - 1, config_flags%fast_dist_reinit_freq) == 0
      reinit_scheduled = do_fastdist .or. config_flags%fire_lsm_reinit
      exact_active_front_calls = 0
      has_pre_reinit_mask = .false.

      if (DEBUG_LOCAL) call Print_message ('calling Prop_level_set...')
      call Prop_level_set (ifds, ifde, jfds, jfde, ifms, ifme, jfms, jfme, &
          grid%num_tiles, grid%i_start, grid%i_end, grid%j_start, grid%j_end, time_start, grid%dt, grid%dx, grid%dy, &
          config_flags%fire_upwinding, config_flags%fire_viscosity, config_flags%fire_viscosity_bg, config_flags%fire_viscosity_band, &
          config_flags%fire_viscosity_ngp, config_flags%fire_lsm_band_ngp, tbound, grid%lfn, grid%lfn_0, grid%lfn_1, grid%lfn_2, &
          grid%lfn_out, grid%tign_g, grid%ros, grid%uf, grid%vf, grid%dzdxf, grid%dzdyf, grid%ros_param, grid%cart_comm, &
          grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, grid%lfn_diag)

      if (grid%lfn_diag%enabled .and. config_flags%use_active_front .and. reinit_scheduled) then
        call Compute_active_front_masks (ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde, &
            grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, config_flags%active_front_band_ngp, grid%cart_comm, &
            grid%lfn_out, grid%nfuel_cat, grid%lfn_diag%active_front_mask, &
            grid%lfn_diag%barrier_contact_front_mask, grid%lfn_diag%band_mask)
        call Update_ros_lfn_error (grid, grid%lfn_diag%active_front_mask)
        exact_active_front_calls = exact_active_front_calls + 1
        has_pre_reinit_mask = .true.
      end if

      if (DEBUG_LOCAL) call Print_message ('calling Stop_if_close_to_bdy...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)

        call Stop_if_close_to_bdy (ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, ifds, jfds, ifde, jfde, grid%lfn_out)
      end do
      !$OMP END PARALLEL DO

      if (DEBUG_LOCAL) call Print_message ('calling Update_ignition_times...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)

        call Update_ignition_times (ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, ifds, jfds, ifde, jfde, &
            time_start, grid%dt, grid%lfn, grid%lfn_out, grid%tign_g)
      end do
      !$OMP END PARALLEL DO

#ifdef DM_PARALLEL
      call Do_halo_exchange_with_corners (grid%tign_g, ifms, ifme, jfms, jfme, grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, N_POINTS_IN_HALO, grid%cart_comm)
#endif

      if (DEBUG_LOCAL) call Print_message ('calling Calc_flame_length...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)

        call Calc_flame_length (ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, &
            grid%ros, grid%ros_param%iboros, grid%flame_length, grid%ros_front, grid%fire_area)
      end do
      !$OMP END PARALLEL DO

      if (do_fastdist) then
        if (DEBUG_LOCAL) call Print_message ('calling Reinit_level_set_fast_dist...')
        call Reinit_level_set_fast_dist (grid%lfn_s0, grid%lfn_out, grid%i_start, grid%i_end, grid%j_start, grid%j_end, &
             ifms, ifme, jfms, jfme, grid%num_tiles, config_flags%fast_dist_reinit_opt, grid%dx, grid%dy, &
             grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, grid%ifds, grid%ifde, grid%jfds, grid%jfde, grid%cart_comm)
      end if

      if (DEBUG_LOCAL) call Print_message ('calling Reinit_level_set...')
      if (grid%lfn_diag%enabled) grid%lfn_diag%lfn_pre_reinit = grid%lfn_out
      if (config_flags%fire_lsm_reinit) call Reinit_level_set (grid%num_tiles, grid%i_start, grid%i_end, grid%j_start, grid%j_end, &
          ifms, ifme, jfms, jfme, &
          ifds, ifde, jfds, jfde, time_start, grid%dt, grid%dx, grid%dy, config_flags%fire_upwinding_reinit, &
          config_flags%fire_lsm_reinit_iter, config_flags%fire_lsm_band_ngp, grid%lfn, grid%lfn_2, grid%lfn_s0, &
          grid%lfn_s1, grid%lfn_s2, grid%lfn_s3, grid%lfn_out, grid%tign_g, grid%cart_comm, &
          grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, config_flags%reinit_pseudot_coef, &
          config_flags%reinit_pseudot_rate, config_flags%reinit_pseudot_cfl, config_flags%reinit_rs_buffer_ngp, grid%lfn_diag)
      if (grid%lfn_diag%enabled) grid%lfn_diag%lfn_post_reinit = grid%lfn_out

      if (DEBUG_LOCAL) call Print_message ('calling Copy_lfnout_to_lfn...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)

        call Copy_lfnout_to_lfn (ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, grid%lfn_out, grid%lfn)
      end do
      !$OMP END PARALLEL DO

#ifdef DM_PARALLEL
      call Do_halo_exchange_with_corners (grid%lfn, ifms, ifme, jfms, jfme, grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, N_POINTS_IN_HALO, grid%cart_comm)
#endif

      if (config_flags%check_isolated_neg_lfn > 0) &
          call Check_isolated_negative_lfn (grid, mode = config_flags%check_isolated_neg_lfn)
      ! Install an aligned perimeter at the inclusive interval end. It begins
      ! propagating next step; zero-time perimeters were installed at initialization.
      ! Mid-step activation would age fuel without proportional propagation.
      ! Check_nml rejects it pending a separate review of split advances.
      if (config_flags%fire_is_real_perim .and. .not. grid%fire_perimeter_ignited) then
        ignition_time = anint (config_flags%fire_ignition_start_time1 / grid%dt) * grid%dt
        if (ignition_time <= time_end) call grid%Ignite_fire_perimeter (ignition_time)
      end if
 
      if (DEBUG_LOCAL) call Print_message ('calling Ignite_fire_line...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)

        if (.not. config_flags%fire_is_real_perim) &
            call Ignite_fire_line (grid%ignition_lines, config_flags%fire_num_ignitions, time_start, time_end, &
                ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, grid%lons, grid%lats, grid%unit_fxlong, &
                grid%unit_fxlat, grid%lfn, grid%tign_g)
      end do
      !$OMP END PARALLEL DO

#ifdef DM_PARALLEL
      call Do_halo_exchange_with_corners (grid%tign_g, ifms, ifme, jfms, jfme, grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, N_POINTS_IN_HALO, grid%cart_comm)
      call Do_halo_exchange_with_corners (grid%lfn, ifms, ifme, jfms, jfme, grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, N_POINTS_IN_HALO, grid%cart_comm)
#endif

      if (grid%lfn_diag%enabled .and. config_flags%use_active_front) then
        call Compute_active_front_masks (ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde, &
            grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, config_flags%active_front_band_ngp, grid%cart_comm, &
            grid%lfn, grid%nfuel_cat, grid%lfn_diag%active_front_mask, &
            grid%lfn_diag%barrier_contact_front_mask, grid%lfn_diag%band_mask)
        exact_active_front_calls = exact_active_front_calls + 1
        if (.not. has_pre_reinit_mask) call Update_ros_lfn_error (grid, grid%lfn_diag%active_front_mask)
      end if
      ! Synchronize ignition changes above, then refresh physical boundaries
      ! before subcell fuel-area and ignition-age interpolation.
      call Extrapol_var_at_bdys (ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde, &
          grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, grid%lfn)
      ! With finite positive lfn throughout the boundary stencil, these ignition
      ! times do not contribute to fuel consumption. Refresh for consistency.
      ! The boundary guard precedes ignition, so newly installed geometry still
      ! needs separate review before assuming this condition at every boundary.
      call Extrapol_var_at_bdys (ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde, &
          grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, grid%tign_g)

      if (DEBUG_LOCAL) call Print_message ('calling Calc_fuel_left...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)
        call Calc_fuel_left (ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, ifts, ifte, jfts, jfte, &
            grid%lfn, grid%tign_g, grid%fuel_time, time_end, grid%dt, grid%fuel_frac, grid%fire_area, &
            grid%fire_area_change_rate, grid%fuel_frac_burnt_dt)
      end do
      !$OMP END PARALLEL DO

      if (grid%lfn_diag%enabled .and. .not. config_flags%use_active_front) then
        grid%lfn_diag%active_front_mask = 0.0
        grid%lfn_diag%barrier_contact_front_mask = 0.0
        call Expand_diagnostic_band (ifms, ifme, jfms, jfme, grid%ifps, grid%ifpe, grid%jfps, grid%jfpe, &
            config_flags%active_front_band_ngp, grid%cart_comm, grid%fire_area_change_rate, grid%nfuel_cat, grid%lfn_diag%band_mask)
        call Update_ros_lfn_error (grid, grid%lfn_diag%band_mask)
      end if

      if (grid%lfn_diag%enabled .and. config_flags%fire_print_msg > 1) then
        write (msg, '(a, i0)') 'Active-front exact connectivity calls this timestep=', exact_active_front_calls
        call Print_message (trim (msg))
      end if

      if (DEBUG_LOCAL) call Print_message ('calling Calc_fire_fluxes...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)
        call Calc_fire_fluxes (grid%dt, grid%fuels, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
            grid%fuel_index, grid%fmc_g, grid%fuel_load_g, grid%fuel_frac_burnt_dt, grid%fgrnhfx, grid%fgrnqfx)
      end do
      !$OMP END PARALLEL DO

      if (DEBUG_LOCAL) call Print_message ('calling Calc_smoke_emissions...')
      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, ifts, ifte, jfts, jfte)
      do ij = 1, grid%num_tiles
        ifts = grid%i_start(ij)
        ifte = grid%i_end(ij)
        jfts = grid%j_start(ij)
        jfte = grid%j_end(ij)

        call Calc_smoke_emissions (grid, config_flags, ifts, ifte, jfts, jfte)
      end do
      !$OMP END PARALLEL DO

      if (DEBUG_LOCAL) call Print_message ('Leaving Advance_fire_model...')

    end subroutine Advance_fire_model

    subroutine Update_ros_lfn_error (grid, support_mask)

      implicit none

      type (state_fire_t), intent (in out) :: grid
      real, dimension(grid%ifms:grid%ifme, grid%jfms:grid%jfme), intent (in) :: support_mask

      integer :: i, j
      real, parameter :: GRAD_NORM_MIN = 100.0 * epsilon (0.0)


      grid%lfn_diag%ros_lfn_error_front = 0.0
      do j = grid%jfps, grid%jfpe
        do i = grid%ifps, grid%ifpe
          if (support_mask(i, j) > 0.5 .and. abs (grid%lfn_diag%grad_norm_ls(i, j)) > GRAD_NORM_MIN) then
            grid%lfn_diag%ros_lfn_error_front(i, j) = &
                -grid%lfn_diag%lfn_tend(i, j) / grid%lfn_diag%grad_norm_ls(i, j) - grid%ros(i, j)
          end if
        end do
      end do

    end subroutine Update_ros_lfn_error

    subroutine Ignite_prescribed_fires (grid, config_flags, time_start, ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde)

      implicit none

      type (namelist_t), intent (in) :: config_flags
      type (state_fire_t), intent (in out) :: grid
      real, intent (in) :: time_start
      integer, intent (in) :: ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde

      real, parameter :: EPSILON = 0.00001
      integer :: i, j, ig, ignitions_done, start_time_ig, end_time_ig, ignited
        ! number of gridpts ignited in a given ignition
      integer :: ignited_tile(config_flags%fire_num_ignitions)


      ig = 1
      start_time_ig = grid%ignition_lines%start_time(ig)
      end_time_ig  = grid%ignition_lines%end_time(ig)
      ignitions_done = 0

      if (config_flags%fire_is_real_perim .and. .not. grid%real_perim_initialized .and. &
          time_start >= start_time_ig .and. time_start < start_time_ig + grid%dt) then
        ignited = 0
        do j = jfts, jfte
          do i = ifts, ifte
            grid%lfn(i, j) = grid%lfn_hist(i, j)
            if (abs(grid%lfn(i, j)) < EPSILON) then
              grid%tign_g(i, j) = time_start
              ignited = ignited + 1
            end if
          end do
        end do

        call Extrapol_var_at_bdys (ifms, ifme, jfms, jfme, ifds, ifde, jfds, jfde, &
            ifts, ifte, jfts, jfte, grid%lfn)

      else if (.not. config_flags%fire_is_real_perim) then
        do ig = 1, config_flags%fire_num_ignitions
          call grid%ignition_lines%Ignite_fire (ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
              ig, time_start, time_start + grid%dt,  grid%lons, grid%lats, grid%unit_fxlong, grid%unit_fxlat, &
              grid%lfn, grid%tign_g, ignited)
          ignitions_done = ignitions_done + 1
          ignited_tile(ignitions_done) = ignited
        end do
      end if

    end subroutine Ignite_prescribed_fires

    subroutine Ignite_fire_line (ignition_lines, num_ignitions, time_start, time_end, &
        ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme, lons, lats, unit_fxlong, unit_fxlat, lfn, tign)

      implicit none

      type (ignition_line_t), intent (in) :: ignition_lines
      integer, intent (in) :: num_ignitions, ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme
      real, intent (in) :: time_start, time_end, unit_fxlong, unit_fxlat
      real, dimension(ifms:ifme, jfms:jfme), intent (in) :: lons, lats
      real, dimension(ifms:ifme, jfms:jfme), intent (in out) :: lfn, tign

      integer :: ig, ignited


      ! Apply each prescribed line; this expansion is separate from propagation.
      do ig = 1, num_ignitions
        call ignition_lines%Ignite_fire (ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
            ig, time_start, time_end, lons, lats, unit_fxlong, unit_fxlat, lfn, tign, ignited)
      end do

    end subroutine Ignite_fire_line

  end module fire_model_mod
