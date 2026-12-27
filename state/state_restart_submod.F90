  submodule (state_mod) state_restart_submod

#ifdef DM_PARALLEL
    use mpi
#endif
    use netcdf, only : nf90_open, nf90_close, nf90_inquire_attribute, nf90_nowrite, nf90_global, nf90_noerr, nf90_enotatt
    use, intrinsic :: iso_fortran_env, only : INT32, REAL32
    use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
    use fuel_mod, only : Prescribed_moisture, MAX_MOISTURE_CLASSES
    use fmc_wrffire_mod, only : fmc_wrffire_t, NAME_VAR_FMC_GC, NAME_ATT_FMOIST_LASTTIME, NAME_ATT_FMOIST_NEXTTIME, &
        NAME_ATT_FMC_INITIALIZED, NAME_ATT_FMC_INITTIME, NAME_DIM_MOISTURE_CLASS
    use mpi_mod, only : Do_halo_exchange_with_corners
    use netcdf_mod, only : Get_netcdf_dim
    use netcdf_mod, only : Add_netcdf_att, Get_netcdf_att, Get_netcdf_var_mpi, Is_netcdf_file_present, Is_netcdf_var_present

    implicit none

    integer, parameter :: RESTART_IO_ROOT = 0, SB40_FORMULATION = 1
    ! Legacy moisture timestamps retain their existing REAL32 consistency check.
    real, parameter :: RESTART_INTERVAL_TOL = 1.0e-6

  contains

    module function Build_restart_file_name (restart_datetime) result (file_restart)

      implicit none

      character (len = *), intent (in) :: restart_datetime
      character (len = :), allocatable :: file_restart

      file_restart = 'fire_restart_'//trim (restart_datetime)//'.nc'

    end function Build_restart_file_name

    module subroutine Handle_restart (this, config_flags, initialize)

      implicit none

      class (state_fire_t), intent (in out) :: this
      type (namelist_t), intent (in) :: config_flags
      logical, intent (in), optional :: initialize

      logical :: do_initialize


      do_initialize = .false.
      if (present (initialize)) do_initialize = initialize

      if (do_initialize .or. .not. this%is_restart_output_initialized) then
        this%restart_step_interval = -1
        if (config_flags%restart_interval > 0) then
          this%restart_step_interval = this%clock%Get_step_at_time (int (config_flags%restart_interval, INT64), 'restart_interval')
        end if
        this%is_restart_output_initialized = .true.
      end if

      if (do_initialize) return

      if (this%restart_step_interval > 0) then
        if (mod (this%itimestep, this%restart_step_interval) == 0) call this%Write_restart (config_flags)
      end if

    end subroutine Handle_restart

    module subroutine Init_restart_dimensions (this, restart_file, ids0, ide0, jds0, jde0, ips, ipe, jps, jpe)

      implicit none

      class (state_fire_t), intent (in out) :: this
      character (len = *), intent (in) :: restart_file
      integer, intent (out) :: ids0, ide0, jds0, jde0, ips, ipe, jps, jpe

      integer :: restart_nx, restart_ny
      integer (kind = INT32) :: att_int32
      integer :: ntasks, px, py, ierr, cart_comm, rank
      integer, dimension(2) :: coords
      character (len = 300) :: msg


      restart_nx = 0
      restart_ny = 0
      if (Is_restart_io_root (this)) then
        call Get_netcdf_att (trim (restart_file), 'global', 'nx', att_int32)
        restart_nx = att_int32
        call Get_netcdf_att (trim (restart_file), 'global', 'ny', att_int32)
        restart_ny = att_int32
      end if
      call Broadcast_restart_integer (this, restart_nx)
      call Broadcast_restart_integer (this, restart_ny)

      ids0 = 1
      ide0 = restart_nx
      jds0 = 1
      jde0 = restart_ny

#ifdef DM_PARALLEL
      if (.not. this%is_cfbm_comm_set) call Stop_simulation ('The MPI CFBM communicator has not been set')

      call Mpi_comm_size (this%cfbm_comm, ntasks, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems getting the number of MPI tasks')
      this%ntasks = ntasks

      call Calc_tasks_in_x_and_y (this%ntasks, restart_nx, restart_ny, px, py)
      this%px = px
      this%py = py
      write (msg, '(a25, 2(1x, i5))') 'MPI TASKS in x and y =', this%px, this%py
      call Print_message (msg)

      call Mpi_cart_create (this%cfbm_comm, N_DIMS, [this%px, this%py], PERIODS, REORDER, cart_comm, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_cart_create')
      this%cart_comm = cart_comm

      call Mpi_comm_rank (this%cart_comm, rank, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_comm_rank ')

      call Mpi_cart_coords (this%cart_comm, rank, N_DIMS, coords, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_cart_coords')

      call Calc_patch_dims (restart_nx, restart_ny, this%px, this%py, coords, ips, ipe, jps, jpe)
#else
      ips = ids0
      ipe = ide0
      jps = jds0
      jpe = jde0
#endif

    end subroutine Init_restart_dimensions

    module subroutine Init_restart_projection (this, restart_file, proj)

      implicit none

      class (state_fire_t), intent (in out) :: this
      character (len = *), intent (in) :: restart_file
      type (proj_lc_t), intent (out) :: proj

      integer :: restart_map_proj, restart_sr_x, restart_sr_y
      integer (kind = INT32) :: att_int32
      real (kind = REAL32) :: att_real32
      real :: restart_dx, restart_dy, restart_cen_lat, restart_cen_lon, restart_stand_lon, restart_true_lat_1, restart_true_lat_2


      restart_dx = 0.0
      restart_dy = 0.0
      restart_map_proj = 0
      restart_sr_x = 0
      restart_sr_y = 0
      restart_cen_lat = 0.0
      restart_cen_lon = 0.0
      restart_stand_lon = 0.0
      restart_true_lat_1 = 0.0
      restart_true_lat_2 = 0.0

      if (Is_restart_io_root (this)) then
        call Get_netcdf_att (trim (restart_file), 'global', 'dx', att_real32)
        restart_dx = att_real32
        call Get_netcdf_att (trim (restart_file), 'global', 'dy', att_real32)
        restart_dy = att_real32
        call Get_netcdf_att (trim (restart_file), 'global', 'map_proj', att_int32)
        restart_map_proj = att_int32
        call Get_netcdf_att (trim (restart_file), 'global', 'sr_x', att_int32)
        restart_sr_x = att_int32
        call Get_netcdf_att (trim (restart_file), 'global', 'sr_y', att_int32)
        restart_sr_y = att_int32
        call Get_netcdf_att (trim (restart_file), 'global', 'cen_lat', att_real32)
        restart_cen_lat = att_real32
        call Get_netcdf_att (trim (restart_file), 'global', 'cen_lon', att_real32)
        restart_cen_lon = att_real32
        call Get_netcdf_att (trim (restart_file), 'global', 'stand_lon', att_real32)
        restart_stand_lon = att_real32
        call Get_netcdf_att (trim (restart_file), 'global', 'true_lat_1', att_real32)
        restart_true_lat_1 = att_real32
        call Get_netcdf_att (trim (restart_file), 'global', 'true_lat_2', att_real32)
        restart_true_lat_2 = att_real32
      end if

      call Broadcast_restart_real (this, restart_dx)
      call Broadcast_restart_real (this, restart_dy)
      call Broadcast_restart_integer (this, restart_map_proj)
      call Broadcast_restart_integer (this, restart_sr_x)
      call Broadcast_restart_integer (this, restart_sr_y)
      call Broadcast_restart_real (this, restart_cen_lat)
      call Broadcast_restart_real (this, restart_cen_lon)
      call Broadcast_restart_real (this, restart_stand_lon)
      call Broadcast_restart_real (this, restart_true_lat_1)
      call Broadcast_restart_real (this, restart_true_lat_2)

      this%dx = restart_dx
      this%dy = restart_dy

      if (restart_map_proj /= 1) call Stop_simulation ('Restart map projection is not supported')

      if (restart_sr_x <= 0 .or. restart_sr_y <= 0) call Stop_simulation ('Restart subgrid ratios must be positive')
      if (mod (this%nx, restart_sr_x) /= 0 .or. mod (this%ny, restart_sr_y) /= 0) &
          call Stop_simulation ('Restart subgrid ratios do not divide fire-grid dimensions')
      if (this%nx / restart_sr_x <= 1 .or. this%ny / restart_sr_y <= 1) &
          call Stop_simulation ('Restart subgrid ratios imply invalid atmospheric dimensions')

      this%cen_lat = restart_cen_lat
      this%cen_lon = restart_cen_lon

      proj = proj_lc_t (cen_lat = this%cen_lat , cen_lon = this%cen_lon, dx = this%dx * restart_sr_x, &
          dy = this%dy * restart_sr_y, &
          standard_lon = restart_stand_lon, true_lat_1 = restart_true_lat_1, &
          true_lat_2 = restart_true_lat_2, nx = this%nx / restart_sr_x - 1, ny = this%ny / restart_sr_y - 1)

      call this%Init_latlons (proj, srx = restart_sr_x, sry = restart_sr_y)

    end subroutine Init_restart_projection

    module subroutine Read_restart_static_fields (this, restart_file)

      implicit none

      class (state_fire_t), intent (in out) :: this
      character (len = *), intent (in) :: restart_file

      call Read_restart_field_2d (trim (restart_file), 'zsf', this%nx, this%ny, &
          this%ifms, this%ifme, this%jfms, this%jfme, this%ifps, this%ifpe, this%jfps, this%jfpe, this%cfbm_comm, this%zsf)
      call Read_restart_field_2d (trim (restart_file), 'dzdxf', this%nx, this%ny, &
          this%ifms, this%ifme, this%jfms, this%jfme, this%ifps, this%ifpe, this%jfps, this%jfpe, this%cfbm_comm, this%dzdxf)
      call Read_restart_field_2d (trim (restart_file), 'dzdyf', this%nx, this%ny, &
          this%ifms, this%ifme, this%jfms, this%jfme, this%ifps, this%ifpe, this%jfps, this%jfpe, this%cfbm_comm, this%dzdyf)
      call Read_restart_field_2d (trim (restart_file), 'nfuel_cat', this%nx, this%ny, &
          this%ifms, this%ifme, this%jfms, this%jfme, this%ifps, this%ifpe, this%jfps, this%jfpe, this%cfbm_comm, this%nfuel_cat)
      call Read_restart_field_2d (trim (restart_file), 'fz0', this%nx, this%ny, &
          this%ifms, this%ifme, this%jfms, this%jfme, this%ifps, this%ifpe, this%jfps, this%jfpe, this%cfbm_comm, this%fz0)

    end subroutine Read_restart_static_fields

    subroutine Require_restart_mpi_comm (this)

      implicit none

      class (state_fire_t), intent (in) :: this


#ifdef DM_PARALLEL
      if (.not. this%is_cfbm_comm_set) call Stop_simulation ('The MPI CFBM communicator has not been set')
#endif

    end subroutine Require_restart_mpi_comm

    function Is_restart_io_root (this) result (am_root)

      implicit none

      class (state_fire_t), intent (in) :: this
      logical :: am_root

      integer :: rank, ierr


#ifdef DM_PARALLEL
      call Require_restart_mpi_comm (this)
      call Mpi_comm_rank (this%cfbm_comm, rank, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_comm_rank ')
      am_root = rank == RESTART_IO_ROOT
#else
      am_root = .true.
#endif

    end function Is_restart_io_root

    subroutine Restart_io_barrier (this)

      implicit none

      class (state_fire_t), intent (in) :: this

      integer :: ierr


#ifdef DM_PARALLEL
      call Require_restart_mpi_comm (this)
      call MPI_Barrier (this%cfbm_comm, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with MPI_Barrier ')
#endif

    end subroutine Restart_io_barrier

    subroutine Broadcast_restart_integer (this, value)

      implicit none

      class (state_fire_t), intent (in) :: this
      integer, intent (in out) :: value

      integer :: ierr


#ifdef DM_PARALLEL
      call Require_restart_mpi_comm (this)
      call MPI_Bcast (value, 1, MPI_INTEGER, RESTART_IO_ROOT, this%cfbm_comm, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with MPI_Bcast for restart integer metadata')
#endif

    end subroutine Broadcast_restart_integer

    subroutine Broadcast_restart_real (this, value)

      implicit none

      class (state_fire_t), intent (in) :: this
      real, intent (in out) :: value

      integer :: packed_value


#ifdef DM_PARALLEL
      packed_value = 0
      if (Is_restart_io_root (this)) packed_value = transfer (value, packed_value)
      call Broadcast_restart_integer (this, packed_value)
      value = transfer (packed_value, value)
#endif

    end subroutine Broadcast_restart_real

    module subroutine Read_restart (this, config_flags)

      implicit none

      class (state_fire_t), intent (in out) :: this
      type (namelist_t), intent (in) :: config_flags

      type (datetime_t) :: datetime_restart, datetime_check
      character (len = :), allocatable :: file_restart
      integer (kind = INT32) :: att_int, restart_year, restart_month, restart_day, restart_hour, restart_minute, restart_second, &
          start_year, start_month, start_day, start_hour, start_minute, start_second
      integer (kind = INT32) :: perimeter_ignited
      integer :: ij, expected_sr_x, expected_sr_y, ierr, rank, stored_classes
      logical, parameter :: DEBUG_LOCAL = .false.


      if (DEBUG_LOCAL) call Print_message ('Entering Read_restart...')

#ifdef DM_PARALLEL
      call Require_restart_mpi_comm (this)
      call Mpi_comm_rank (this%cfbm_comm, rank, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_comm_rank ')
#else
      rank = 0
#endif

      if (config_flags%ideal_opt /= 0 .and. config_flags%ideal_opt /= 1) &
          call Stop_simulation ('Read_restart is implemented for standalone idealized and real runs only')

      datetime_restart = datetime_t (config_flags%start_year, config_flags%start_month, config_flags%start_day, &
          config_flags%start_hour, config_flags%start_minute, config_flags%start_second)
      file_restart = Build_restart_file_name (datetime_restart%datetime)

      if (rank == 0) then
        call Is_netcdf_file_present (file_restart)

        call Validate_restart_integer (file_restart, 'restart_year', config_flags%start_year)
        call Validate_restart_integer (file_restart, 'restart_month', config_flags%start_month)
        call Validate_restart_integer (file_restart, 'restart_day', config_flags%start_day)
        call Validate_restart_integer (file_restart, 'restart_hour', config_flags%start_hour)
        call Validate_restart_integer (file_restart, 'restart_minute', config_flags%start_minute)
        call Validate_restart_integer (file_restart, 'restart_second', config_flags%start_second)

        call Validate_restart_integer (file_restart, 'nx', this%nx)
        call Validate_restart_integer (file_restart, 'ny', this%ny)
        call Validate_restart_real (file_restart, 'dt', this%dt)
        if (Has_restart_attribute (file_restart, 'clock_seconds') .neqv. &
            Has_restart_attribute (file_restart, 'clock_steps')) &
            call Stop_simulation ('Incomplete restart clock metadata')
        if (Has_restart_attribute (file_restart, 'clock_seconds') .neqv. &
            Has_restart_attribute (file_restart, 'interval_atm')) &
            call Stop_simulation ('Incomplete restart clock metadata')
        if (Has_restart_attribute (file_restart, 'clock_seconds')) then
          call Validate_restart_integer (file_restart, 'clock_seconds', this%clock%seconds)
          call Validate_restart_integer (file_restart, 'clock_steps', this%clock%steps)
          if (config_flags%ideal_opt == 0) &
              call Validate_restart_integer (file_restart, 'interval_atm', config_flags%interval_atm)
        else if (config_flags%ideal_opt == 0) then
          ! Old files did not record the cadence that produced the saved forcing.
          call Stop_simulation ('Legacy restart lacks interval_atm metadata; forcing schedule compatibility is unknown')
        end if
        call Validate_restart_real (file_restart, 'dx', this%dx)
        call Validate_restart_real (file_restart, 'dy', this%dy)
        call Validate_restart_real (file_restart, 'cen_lat', this%cen_lat)
        call Validate_restart_real (file_restart, 'cen_lon', this%cen_lon)
        expected_sr_x = nint (this%proj%dx / this%dx)
        expected_sr_y = nint (this%proj%dy / this%dy)
        call Validate_restart_integer (file_restart, 'map_proj', 1)
        call Validate_restart_integer (file_restart, 'sr_x', expected_sr_x)
        call Validate_restart_integer (file_restart, 'sr_y', expected_sr_y)
        call Validate_restart_integer (file_restart, 'ideal_opt', config_flags%ideal_opt)
        call Validate_restart_integer (file_restart, 'fuel_opt', config_flags%fuel_opt)
        if (config_flags%fuel_opt == FUEL_SCOTT_BURGAN) then
          ! Component ROS requires total dry inventory and separate live FMC.
          ! Earlier dead-only SB40 files cannot reconstruct that state safely.
          if (.not. Has_restart_attribute (file_restart, 'sb40_formulation')) &
              call Stop_simulation ('SB40 restart lacks component formulation metadata')
          call Validate_restart_integer (file_restart, 'sb40_formulation', SB40_FORMULATION)
          if (config_flags%fmoist_run) then
            ! Reject a truncated or extended moisture axis before the MPI read.
            ! The last two classes must represent herbaceous and woody moisture.
            call Get_netcdf_dim (file_restart, NAME_DIM_MOISTURE_CLASS, stored_classes)
            if (stored_classes /= this%fuels%n_moisture_classes) &
                call Stop_simulation ('SB40 restart requires six moisture classes')
          else
            call Validate_restart_real (file_restart, 'fuelmc_g', config_flags%fuelmc_g)
            call Validate_restart_real (file_restart, 'fuelmc_g_live', config_flags%fuelmc_g_live)
            call Validate_restart_real (file_restart, 'fuelmc_g_woody', config_flags%fuelmc_g_woody)
          end if
        end if
        call Validate_restart_integer (file_restart, 'ros_opt', config_flags%ros_opt)
        call Validate_restart_integer (file_restart, 'fmc_opt', config_flags%fmc_opt)
        if (Has_restart_attribute (file_restart, 'fmoist_run')) then
          call Validate_restart_integer (file_restart, 'fmoist_run', merge (1, 0, config_flags%fmoist_run))
          if (config_flags%fmoist_run) then
            call Validate_restart_integer (file_restart, 'fmoist_freq', config_flags%fmoist_freq)
            call Validate_restart_real (file_restart, 'fmoist_dt', config_flags%fmoist_dt)
          end if
        else
          if (Is_netcdf_var_present (file_restart, NAME_VAR_FMC_GC) .neqv. config_flags%fmoist_run) &
              call Stop_simulation ('Legacy restart moisture activation differs from fmoist_run')
          if (Has_restart_attribute (file_restart, NAME_ATT_FMC_INITIALIZED)) &
              call Stop_simulation ('Restart moisture cadence metadata is incomplete')
        end if
        call Validate_restart_integer (file_restart, 'emis_opt', config_flags%emis_opt)
        call Validate_restart_integer (file_restart, 'fire_upwinding', config_flags%fire_upwinding)
        call Validate_restart_integer (file_restart, 'fire_upwinding_reinit', config_flags%fire_upwinding_reinit)
        call Validate_restart_integer (file_restart, 'fire_lsm_reinit_iter', config_flags%fire_lsm_reinit_iter)
        call Validate_restart_real (file_restart, 'fire_viscosity', config_flags%fire_viscosity)
        call Validate_restart_real (file_restart, 'fire_viscosity_bg', config_flags%fire_viscosity_bg)
        call Validate_restart_integer (file_restart, 'fire_viscosity_ngp', config_flags%fire_viscosity_ngp)
        call Validate_restart_real (file_restart, 'fire_viscosity_band', config_flags%fire_viscosity_band)
        call Validate_restart_real (file_restart, 'reinit_pseudot_coef', config_flags%reinit_pseudot_coef)

        select case (config_flags%ideal_opt)
          case (0)
            call Validate_restart_real (file_restart, 'stand_lon', this%proj%standard_lon)
            call Validate_restart_real (file_restart, 'true_lat_1', this%proj%true_lat_1)
            call Validate_restart_real (file_restart, 'true_lat_2', this%proj%true_lat_2)

          case (1)
            call Validate_restart_real (file_restart, 'stand_lon', config_flags%stand_lon)
            call Validate_restart_real (file_restart, 'true_lat_1', config_flags%true_lat_1)
            call Validate_restart_real (file_restart, 'true_lat_2', config_flags%true_lat_2)
        end select

        call Get_netcdf_att (file_restart, 'global', 'start_year', start_year)
        call Get_netcdf_att (file_restart, 'global', 'start_month', start_month)
        call Get_netcdf_att (file_restart, 'global', 'start_day', start_day)
        call Get_netcdf_att (file_restart, 'global', 'start_hour', start_hour)
        call Get_netcdf_att (file_restart, 'global', 'start_minute', start_minute)
        call Get_netcdf_att (file_restart, 'global', 'start_second', start_second)

        call Get_netcdf_att (file_restart, 'global', 'restart_year', restart_year)
        call Get_netcdf_att (file_restart, 'global', 'restart_month', restart_month)
        call Get_netcdf_att (file_restart, 'global', 'restart_day', restart_day)
        call Get_netcdf_att (file_restart, 'global', 'restart_hour', restart_hour)
        call Get_netcdf_att (file_restart, 'global', 'restart_minute', restart_minute)
        call Get_netcdf_att (file_restart, 'global', 'restart_second', restart_second)

        call Get_netcdf_att (file_restart, 'global', 'fire_perimeter_ignited', perimeter_ignited)
        if (perimeter_ignited /= 0 .and. perimeter_ignited /= 1) &
            call Stop_simulation ('Restart fire_perimeter_ignited must be 0 or 1')

        call Get_netcdf_att (file_restart, 'global', 'itimestep', att_int)
      end if

      call Broadcast_restart_integer (this, start_year)
      call Broadcast_restart_integer (this, start_month)
      call Broadcast_restart_integer (this, start_day)
      call Broadcast_restart_integer (this, start_hour)
      call Broadcast_restart_integer (this, start_minute)
      call Broadcast_restart_integer (this, start_second)
      call Broadcast_restart_integer (this, restart_year)
      call Broadcast_restart_integer (this, restart_month)
      call Broadcast_restart_integer (this, restart_day)
      call Broadcast_restart_integer (this, restart_hour)
      call Broadcast_restart_integer (this, restart_minute)
      call Broadcast_restart_integer (this, restart_second)
      call Broadcast_restart_integer (this, att_int)
      this%itimestep = att_int
      call Broadcast_restart_integer (this, perimeter_ignited)
      this%fire_perimeter_ignited = perimeter_ignited == 1

      this%datetime_start = datetime_t (start_year, start_month, start_day, start_hour, start_minute, start_second)
      this%datetime_now = datetime_t (restart_year, restart_month, restart_day, restart_hour, restart_minute, restart_second)

      datetime_check = this%clock%Get_datetime_at_step (this%datetime_start, int (this%itimestep, INT64))
      if (datetime_check /= this%datetime_now) call Stop_simulation ('Restart clock is inconsistent with itimestep and dt')

      call this%Set_event_schedule ()

      call Read_restart_field (file_restart, 'lfn', this%lfn)
      call Read_restart_field (file_restart, 'lfn_hist', this%lfn_hist)
      call Read_restart_field (file_restart, 'lfn_0', this%lfn_0)
      call Read_restart_field (file_restart, 'lfn_1', this%lfn_1)
      call Read_restart_field (file_restart, 'lfn_2', this%lfn_2)
      call Read_restart_field (file_restart, 'lfn_s0', this%lfn_s0)
      call Read_restart_field (file_restart, 'lfn_s1', this%lfn_s1)
      call Read_restart_field (file_restart, 'lfn_s2', this%lfn_s2)
      call Read_restart_field (file_restart, 'lfn_s3', this%lfn_s3)
      call Read_restart_field (file_restart, 'lfn_out', this%lfn_out)
      call Read_restart_field (file_restart, 'tign_g', this%tign_g)
      call Get_netcdf_var_mpi (file_restart, this%cfbm_comm, this%nx, this%ny, &
          this%ifps, this%ifpe, this%jfps, this%jfpe, 'fuel_frac', &
          this%fuel_frac(this%ifps:this%ifpe, this%jfps:this%jfpe))
      call Read_restart_field (file_restart, 'fire_area', this%fire_area)
      call Get_netcdf_var_mpi (file_restart, this%cfbm_comm, this%nx, this%ny, &
          this%ifps, this%ifpe, this%jfps, this%jfpe, 'fuel_frac_burnt_dt', &
          this%fuel_frac_burnt_dt(this%ifps:this%ifpe, this%jfps:this%jfpe))
      call Read_restart_field (file_restart, 'fgrnhfx', this%fgrnhfx)
      call Read_restart_field (file_restart, 'fgrnqfx', this%fgrnqfx)
      call Read_restart_field (file_restart, 'fcanhfx', this%fcanhfx)
      call Read_restart_field (file_restart, 'fcanqfx', this%fcanqfx)
      call Read_restart_field (file_restart, 'flame_length', this%flame_length)
      call Read_restart_field (file_restart, 'ros', this%ros)
      call Read_restart_field (file_restart, 'ros_front', this%ros_front)
      call Read_restart_field (file_restart, 'emis_smoke', this%emis_smoke)
      call Read_restart_field (file_restart, 'fmc_g', this%fmc_g)
      call Read_restart_field (file_restart, 'fuel_load_g', this%fuel_load_g)
      call Read_restart_field (file_restart, 'fuel_time', this%fuel_time)
      call Read_restart_field (file_restart, 'zsf', this%zsf)
      call Read_restart_field (file_restart, 'dzdxf', this%dzdxf)
      call Read_restart_field (file_restart, 'dzdyf', this%dzdyf)
      ! Standalone restart initialization already resolved the checkpoint map.
      ! Host initialization can instead supply a separate map. In that case the
      ! restored codes must replace it before checking moisture or rebuilding ROS.
      if (this%init_mode /= INIT_MODE_RESTART) then
        call Read_restart_field (file_restart, 'nfuel_cat', this%nfuel_cat)
        call this%fuels%Resolve_fuel_indices (this%ifms, this%ifme, this%jfms, this%jfme, this%num_tiles, &
            this%i_start, this%i_end, this%j_start, this%j_end, this%nfuel_cat, this%fuel_index, this%cart_comm)
      end if
      call Read_restart_field (file_restart, 'uf', this%uf)
      call Read_restart_field (file_restart, 'vf', this%vf)
      call Read_restart_field (file_restart, 'fz0', this%fz0)

      if (config_flags%ideal_opt == 0) then
        call Read_restart_field (file_restart, 'fire_t2', this%fire_t2)
        call Read_restart_field (file_restart, 'fire_q2', this%fire_q2)
        call Read_restart_field (file_restart, 'fire_psfc', this%fire_psfc)
        call Read_restart_field (file_restart, 'fire_rain', this%fire_rain)
        if (config_flags%fmoist_run) then
          call Read_restart_field (file_restart, 'fire_t2_old', this%fire_t2_old)
          call Read_restart_field (file_restart, 'fire_q2_old', this%fire_q2_old)
          call Read_restart_field (file_restart, 'fire_psfc_old', this%fire_psfc_old)
          call Read_restart_field (file_restart, 'fire_rain_old', this%fire_rain_old)
        end if
      end if
      if (config_flags%fmoist_run) call Read_restart_fmc (file_restart)

      call Exchange_restart_halos ()

      if (allocated (this%ros_param) .and. allocated (this%fuels)) then
        do ij = 1, this%num_tiles
          ! Validate the stored mean before rebuilding coefficients. For SB40
          ! it must also agree with the moisture used for spread on this tile.
          call this%fmc_param%Check_fmc (this%ifms, this%ifme, this%jfms, this%jfme, this%i_start(ij), this%i_end(ij), &
              this%j_start(ij), this%j_end(ij), this%fuel_index, this%fuels%no_fuel_cat, this%fmc_g, 'Restart')
          if (config_flags%fmoist_run) then
            select type (fmc => this%fmc_param)
              type is (fmc_wrffire_t)
                if (config_flags%fuel_opt == FUEL_SCOTT_BURGAN) call Check_sb40_mean (ij, fmc)
                call this%ros_param%Set_evolving_params (this%ifms, this%ifme, this%jfms, this%jfme, this%i_start(ij), &
                    this%i_end(ij), this%j_start(ij), this%j_end(ij), this%fuels, this%fuel_index, this%fmc_g, fmc%fmc_gc)
              class default
                call Stop_simulation ('Restart ROS reconstruction requires a supported moisture component')
            end select
          else
            if (config_flags%fuel_opt == FUEL_SCOTT_BURGAN) call Check_sb40_mean (ij)
            call this%ros_param%Set_prescribed_params (this%ifms, this%ifme, this%jfms, this%jfme, this%i_start(ij), &
                this%i_end(ij), this%j_start(ij), this%j_end(ij), this%fuels, this%fuel_index, this%fmc_g)
          end if
        end do
      end if

      if (DEBUG_LOCAL) call Print_message ('Leaving Read_restart...')

    contains

      !---------------
      subroutine Check_sb40_mean (tile, fmc)

        implicit none

        integer, intent (in) :: tile
        type (fmc_wrffire_t), intent (in), optional :: fmc

        integer :: i, j, k
        real :: moisture(MAX_MOISTURE_CLASSES), expected
        character (len = 200) :: message

        ! A finite but stale mean changes latent heat before the next FMC
        ! update. Check the saved state without modifying it or its clock.
        ! Both paths use the same SB40 dry-load mean, including curing.
        moisture = Prescribed_moisture (config_flags%fuelmc_g, config_flags%fuelmc_g_live, config_flags%fuelmc_g_woody)
        do j = this%j_start(tile), this%j_end(tile)
          do i = this%i_start(tile), this%i_end(tile)
            k = this%fuel_index(i, j)
            if (k == this%fuels%no_fuel_cat) cycle
            if (present (fmc)) then
              expected = this%fuels%Calc_evolving_moisture (k, fmc%fmc_gc(i, :, j), fmc%fmc_gw(k, :))
            else
              expected = this%fuels%Calc_prescribed_moisture (k, moisture)
            end if
            ! Allow rounding in a six-term default-real weighted mean across
            ! builds. Near zero, retain the scale of the expected moisture.
            if (.not. ieee_is_finite (expected)) call Stop_simulation ('Restart SB40 moisture mean is nonfinite')
            if (abs (this%fmc_g(i, j) - expected) > MAX_MOISTURE_CLASSES * spacing (expected)) then
              write (message, '(a,2(1x,i0),a,2(1x,es14.6))') 'Restart SB40 moisture mismatch at i,j', i, j, &
                  ' saved and expected [kg/kg]', this%fmc_g(i, j), expected
              call Stop_simulation (message)
            end if
          end do
        end do

      end subroutine Check_sb40_mean

      !---------------
      subroutine Exchange_restart_halos ()

        implicit none


#ifdef DM_PARALLEL
        call Exchange_restart_field (this%lfn)
        call Exchange_restart_field (this%lfn_hist)
        call Exchange_restart_field (this%lfn_0)
        call Exchange_restart_field (this%lfn_1)
        call Exchange_restart_field (this%lfn_2)
        call Exchange_restart_field (this%lfn_s0)
        call Exchange_restart_field (this%lfn_s1)
        call Exchange_restart_field (this%lfn_s2)
        call Exchange_restart_field (this%lfn_s3)
        call Exchange_restart_field (this%lfn_out)
        call Exchange_restart_field (this%tign_g)
        call Do_halo_exchange_with_corners (this%fuel_frac, &
            this%ifms, this%ifme, this%jfms, this%jfme, &
            this%ifps, this%ifpe, this%jfps, this%jfpe, N_POINTS_IN_HALO, this%cart_comm)
        call Exchange_restart_field (this%fire_area)
        call Do_halo_exchange_with_corners (this%fuel_frac_burnt_dt, &
            this%ifms, this%ifme, this%jfms, this%jfme, &
            this%ifps, this%ifpe, this%jfps, this%jfpe, N_POINTS_IN_HALO, this%cart_comm)
        call Exchange_restart_field (this%fgrnhfx)
        call Exchange_restart_field (this%fgrnqfx)
        call Exchange_restart_field (this%fcanhfx)
        call Exchange_restart_field (this%fcanqfx)
        call Exchange_restart_field (this%flame_length)
        call Exchange_restart_field (this%ros)
        call Exchange_restart_field (this%ros_front)
        call Exchange_restart_field (this%emis_smoke)
        call Exchange_restart_field (this%fmc_g)
        call Exchange_restart_field (this%fuel_load_g)
        call Exchange_restart_field (this%fuel_time)
        call Exchange_restart_field (this%zsf)
        call Exchange_restart_field (this%dzdxf)
        call Exchange_restart_field (this%dzdyf)
        call Exchange_restart_field (this%nfuel_cat)
        call Exchange_restart_field (this%uf)
        call Exchange_restart_field (this%vf)
        call Exchange_restart_field (this%fz0)

        if (config_flags%ideal_opt == 0) then
          call Exchange_restart_field (this%fire_t2)
          call Exchange_restart_field (this%fire_q2)
          call Exchange_restart_field (this%fire_psfc)
          call Exchange_restart_field (this%fire_rain)
          if (config_flags%fmoist_run) then
            call Exchange_restart_field (this%fire_t2_old)
            call Exchange_restart_field (this%fire_q2_old)
            call Exchange_restart_field (this%fire_psfc_old)
            call Exchange_restart_field (this%fire_rain_old)
          end if
        end if

        if (config_flags%fmoist_run) call Exchange_restart_fmc_halos ()
#endif

      end subroutine Exchange_restart_halos

      subroutine Exchange_restart_field (var)

        implicit none

        real, dimension(this%ifms:this%ifme, this%jfms:this%jfme), intent (in out) :: var


#ifdef DM_PARALLEL
        call Do_halo_exchange_with_corners (var, this%ifms, this%ifme, this%jfms, this%jfme, &
            this%ifps, this%ifpe, this%jfps, this%jfpe, N_POINTS_IN_HALO, this%cart_comm)
#endif

      end subroutine Exchange_restart_field

      subroutine Exchange_restart_fmc_halos ()

        implicit none

        integer :: k, n_moisture_classes


#ifdef DM_PARALLEL
        if (.not. allocated (this%fmc_param)) call Stop_simulation ('FMC restart halo exchange requires allocated fmc_param')

        select type (fmc_param => this%fmc_param)
          type is (fmc_wrffire_t)
            if (.not. allocated (fmc_param%fmc_gc)) call Stop_simulation ('FMC restart halo exchange requires allocated fmc_gc')

            n_moisture_classes = size (fmc_param%fmc_gc, 2)
            do k = 1, n_moisture_classes
              call Do_halo_exchange_with_corners (fmc_param%fmc_gc(this%ifms:this%ifme, k, this%jfms:this%jfme), &
                  this%ifms, this%ifme, this%jfms, this%jfme, &
                  this%ifps, this%ifpe, this%jfps, this%jfpe, N_POINTS_IN_HALO, this%cart_comm)
            end do

          class default
            call Stop_simulation ('Restart halo exchange is not implemented for selected FMC component')
        end select
#endif

      end subroutine Exchange_restart_fmc_halos

      subroutine Read_restart_field (file_name, var_name, var)

        implicit none

        character (len = *), intent (in) :: file_name, var_name
        real, dimension(this%ifms:this%ifme, this%jfms:this%jfme), intent (in out) :: var


        call Get_netcdf_var_mpi (file_name, this%cfbm_comm, this%nx, this%ny, &
            this%ifps, this%ifpe, this%jfps, this%jfpe, var_name, var(this%ifps:this%ifpe, this%jfps:this%jfpe))

      end subroutine Read_restart_field

      subroutine Read_restart_fmc (file_name)

        implicit none

        character (len = *), intent (in) :: file_name

        real (kind = REAL32) :: att_real32
        real :: fmoist_lasttime, fmoist_nexttime, initialization_time
        integer :: n_moisture_classes, initialized, i, j


        if (.not. allocated (this%fmc_param)) call Stop_simulation ('FMC restart read requires allocated fmc_param')

        select type (fmc_param => this%fmc_param)
          type is (fmc_wrffire_t)
            if (.not. allocated (fmc_param%fmc_gc)) call Stop_simulation ('FMC restart read requires allocated fmc_gc')

            n_moisture_classes = size (fmc_param%fmc_gc, 2)
            call Get_netcdf_var_mpi (file_name, this%cfbm_comm, this%nx, this%ny, n_moisture_classes, &
                this%ifps, this%ifpe, this%jfps, this%jfpe, NAME_VAR_FMC_GC, &
                fmc_param%fmc_gc(this%ifps:this%ifpe, 1:n_moisture_classes, this%jfps:this%jfpe))

            call fmc_param%Check_moisture_classes (this%ifms, this%ifme, this%jfms, this%jfme, &
                this%ifps, this%ifpe, this%jfps, this%jfpe, this%fuel_index, this%fuels%no_fuel_cat, 'Restart')

            fmoist_lasttime = 0.0
            fmoist_nexttime = 0.0
            initialization_time = 0.0
            initialized = 0
            if (rank == 0) then
              call Get_netcdf_att (file_name, 'global', NAME_ATT_FMOIST_LASTTIME, att_real32)
              fmoist_lasttime = att_real32
              call Get_netcdf_att (file_name, 'global', NAME_ATT_FMOIST_NEXTTIME, att_real32)
              fmoist_nexttime = att_real32
              if (Has_restart_attribute (file_name, NAME_ATT_FMC_INITIALIZED)) then
                call Get_netcdf_att (file_name, 'global', NAME_ATT_FMC_INITIALIZED, initialized)
                call Get_netcdf_att (file_name, 'global', NAME_ATT_FMC_INITTIME, att_real32)
                initialization_time = att_real32
              else
                if (Has_restart_attribute (file_name, NAME_ATT_FMC_INITTIME) .or. &
                    Has_restart_attribute (file_name, 'fmoist_run')) &
                    call Stop_simulation ('Restart moisture initialization metadata is incomplete')
                ! PR #39 advances nexttime only for time-based moisture. A zero
                ! nexttime cannot distinguish initialized from defective step runs.
                if (config_flags%fmoist_freq /= 0 .or. fmoist_nexttime <= fmoist_lasttime) &
                    call Stop_simulation ('Legacy restart cannot establish moisture initialization for step-based cadence')
                if (abs ((fmoist_nexttime - fmoist_lasttime) - config_flags%fmoist_dt) > &
                    RESTART_INTERVAL_TOL * max (1.0, abs (config_flags%fmoist_dt))) &
                    call Stop_simulation ('Legacy restart moisture interval differs from fmoist_dt')
                initialization_time = this%dt
                initialized = 1
              end if
              if (initialized /= 1) call Stop_simulation ('Restart moisture state is not initialized')
              if (.not. all (ieee_is_finite ([initialization_time, fmoist_lasttime, fmoist_nexttime]))) &
                  call Stop_simulation ('Restart moisture times must be finite')
              if (initialization_time < this%dt .or. fmoist_lasttime < initialization_time .or. &
                  fmoist_lasttime > this%itimestep * this%dt .or. fmoist_nexttime < 0.0) &
                  call Stop_simulation ('Restart moisture times are inconsistent with the fire clock')
              if (config_flags%fmoist_freq == 0 .and. fmoist_nexttime <= fmoist_lasttime) &
                  call Stop_simulation ('Restart next moisture update must follow the last update')
            end if
            call Broadcast_restart_real (this, fmoist_lasttime)
            call Broadcast_restart_real (this, fmoist_nexttime)
            call Broadcast_restart_real (this, initialization_time)
            call Broadcast_restart_integer (this, initialized)
            fmc_param%fmoist_lasttime = fmoist_lasttime
            fmc_param%fmoist_nexttime = fmoist_nexttime
            fmc_param%initialization_time = initialization_time
            fmc_param%initialized = initialized == 1
            fmc_param%dt_moisture = 0.0

            do j = this%jfps, this%jfpe
              do i = this%ifps, this%ifpe
                if (.not. all (ieee_is_finite (fmc_param%fmc_gc(i,:,j))) .or. &
                    any (fmc_param%fmc_gc(i,:,j) < 0.0) .or. any (fmc_param%fmc_gc(i,:,j) >= NF90_FILL_FLOAT)) &
                    call Stop_simulation ('Restart class moisture must be finite, available and nonnegative')
                if (.not. all (ieee_is_finite ([this%fire_t2_old(i,j), this%fire_psfc_old(i,j), &
                    this%fire_q2_old(i,j), this%fire_rain_old(i,j)]))) &
                    call Stop_simulation ('Restart moisture forcing history must be finite')
                if (this%fire_t2_old(i,j) <= 0.0 .or. this%fire_psfc_old(i,j) <= 0.0 .or. &
                    this%fire_q2_old(i,j) < 0.0 .or. this%fire_rain_old(i,j) < 0.0 .or. &
                    any ([this%fire_t2_old(i,j), this%fire_psfc_old(i,j), this%fire_q2_old(i,j), &
                    this%fire_rain_old(i,j)] >= NF90_FILL_FLOAT)) &
                    call Stop_simulation ('Restart moisture forcing history is unavailable or invalid')
              end do
            end do

          class default
            call Stop_simulation ('Restart read is not implemented for selected FMC component')
        end select

      end subroutine Read_restart_fmc


    end subroutine Read_restart

    subroutine Read_restart_field_2d (file_name, var_name, nx, ny, ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, cfbm_comm, var)

      implicit none

      character (len = *), intent (in) :: file_name, var_name
      integer, intent (in) :: nx, ny, ifms, ifme, jfms, jfme, ifps, ifpe, jfps, jfpe, cfbm_comm
      real, dimension(ifms:ifme, jfms:jfme), intent (in out) :: var


      call Get_netcdf_var_mpi (file_name, cfbm_comm, nx, ny, ifps, ifpe, jfps, jfpe, &
          var_name, var(ifps:ifpe, jfps:jfpe))

    end subroutine Read_restart_field_2d

    logical function Has_restart_attribute (file_name, att_name) result (present_attribute)
      character (len = *), intent (in) :: file_name, att_name
      integer :: ncid, status, close_status

      status = nf90_open (file_name, nf90_nowrite, ncid)
      if (status /= nf90_noerr) call Stop_simulation ('Cannot open restart metadata: '//file_name)
      status = nf90_inquire_attribute (ncid, nf90_global, att_name)
      close_status = nf90_close (ncid)
      if (close_status /= nf90_noerr) call Stop_simulation ('Cannot close restart metadata: '//file_name)
      if (status /= nf90_noerr .and. status /= nf90_enotatt) call Stop_simulation ('Cannot inspect restart attribute: '//att_name)
      present_attribute = status == nf90_noerr
    end function Has_restart_attribute

    subroutine Validate_restart_integer (file_name, att_name, expected_value)

      implicit none

      character (len = *), intent (in) :: file_name, att_name
      integer, intent (in) :: expected_value

      integer (kind = INT32) :: att_value
      character (len = :), allocatable :: msg


      call Get_netcdf_att (file_name, 'global', att_name, att_value)
      if (att_value /= expected_value) then
        msg = 'Restart metadata mismatch: '//trim (att_name)
        call Stop_simulation (msg)
      end if

    end subroutine Validate_restart_integer

    subroutine Validate_restart_real (file_name, att_name, expected_value)

      implicit none

      character (len = *), intent (in) :: file_name, att_name
      real, intent (in) :: expected_value

      real (kind = REAL32) :: att_value, tolerance
      character (len = :), allocatable :: msg


      call Get_netcdf_att (file_name, 'global', att_name, att_value)
      if (.not. ieee_is_finite (att_value)) call Stop_simulation ('Nonfinite restart metadata: '//trim (att_name))
      tolerance = max (1.0e-6_REAL32, abs (real (expected_value, kind = REAL32)) * 1.0e-6_REAL32)
      if (abs (att_value - real (expected_value, kind = REAL32)) > tolerance) then
        msg = 'Restart metadata mismatch: '//trim (att_name)
        call Stop_simulation (msg)
      end if

    end subroutine Validate_restart_real

    module subroutine Write_restart (this, config_flags)

      implicit none

      class (state_fire_t), intent (in) :: this
      type (namelist_t), intent (in) :: config_flags

      character (len = :), allocatable :: file_restart
      integer :: start_year, start_month, start_day, start_hour, start_minute, start_second, &
          restart_year, restart_month, restart_day, restart_hour, restart_minute, restart_second
      integer :: restart_sr_x, restart_sr_y, rank, ierr
      logical, parameter :: DEBUG_LOCAL = .false.


      if (DEBUG_LOCAL) call Print_message ('Entering Write_restart...')

#ifdef DM_PARALLEL
      if (.not. this%is_cfbm_comm_set) call Stop_simulation ('The MPI CFBM communicator has not been set')
      call Mpi_comm_rank (this%cfbm_comm, rank, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_comm_rank ')
#else
      rank = 0
#endif

      if (config_flags%ideal_opt /= 0 .and. config_flags%ideal_opt /= 1) &
          call Stop_simulation ('Write_restart is implemented for standalone idealized and real runs only')

      call this%Check_model_clock ()
      if (this%datetime_now%Get_frac_ss () /= 0.0) &
          call Stop_simulation ('Restart writes require a whole-second fire clock boundary')
      file_restart = Build_restart_file_name (this%datetime_now%datetime)

      call this%datetime_start%Get_datetime_as_ints (start_year, start_month, start_day, start_hour, start_minute, start_second)
      call this%datetime_now%Get_datetime_as_ints (restart_year, restart_month, restart_day, restart_hour, restart_minute, restart_second)
      restart_sr_x = nint (this%proj%dx / this%dx)
      restart_sr_y = nint (this%proj%dy / this%dy)
      if (restart_sr_x <= 0 .or. restart_sr_y <= 0) call Stop_simulation ('Restart subgrid ratios must be positive')

      if (rank == 0) then
        call Create_netcdf_file (file_name = file_restart)
        call Add_netcdf_dim (file_restart, NAME_DIM_X, this%nx)
        call Add_netcdf_dim (file_restart, NAME_DIM_Y, this%ny)

        call Add_netcdf_att (file_restart, 'global', 'start_year', int (start_year, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'start_month', int (start_month, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'start_day', int (start_day, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'start_hour', int (start_hour, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'start_minute', int (start_minute, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'start_second', int (start_second, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'restart_year', int (restart_year, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'restart_month', int (restart_month, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'restart_day', int (restart_day, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'restart_hour', int (restart_hour, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'restart_minute', int (restart_minute, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'restart_second', int (restart_second, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'itimestep', int (this%itimestep, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fire_perimeter_ignited', &
            int (merge (1, 0, this%fire_perimeter_ignited), kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'nx', int (this%nx, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'ny', int (this%ny, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'dt', real (this%dt, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'clock_seconds', int (this%clock%seconds, INT32))
        call Add_netcdf_att (file_restart, 'global', 'clock_steps', int (this%clock%steps, INT32))
        call Add_netcdf_att (file_restart, 'global', 'interval_atm', int (config_flags%interval_atm, INT32))
        call Add_netcdf_att (file_restart, 'global', 'dx', real (this%dx, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'dy', real (this%dy, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'cen_lat', real (this%cen_lat, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'cen_lon', real (this%cen_lon, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'map_proj', int (1, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'sr_x', int (restart_sr_x, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'sr_y', int (restart_sr_y, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'stand_lon', real (this%proj%standard_lon, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'true_lat_1', real (this%proj%true_lat_1, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'true_lat_2', real (this%proj%true_lat_2, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'ideal_opt', int (config_flags%ideal_opt, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fuel_opt', int (config_flags%fuel_opt, kind = INT32))
        if (config_flags%fuel_opt == FUEL_SCOTT_BURGAN) then
          call Add_netcdf_att (file_restart, 'global', 'sb40_formulation', int (SB40_FORMULATION, INT32))
          call Add_netcdf_att (file_restart, 'global', 'fuelmc_g', real (config_flags%fuelmc_g, kind = REAL32))
          call Add_netcdf_att (file_restart, 'global', 'fuelmc_g_live', real (config_flags%fuelmc_g_live, kind = REAL32))
          call Add_netcdf_att (file_restart, 'global', 'fuelmc_g_woody', real (config_flags%fuelmc_g_woody, kind = REAL32))
        end if
        call Add_netcdf_att (file_restart, 'global', 'ros_opt', int (config_flags%ros_opt, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fmc_opt', int (config_flags%fmc_opt, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fmoist_run', int (merge (1, 0, config_flags%fmoist_run), kind = INT32))
        if (config_flags%fmoist_run) then
          call Add_netcdf_att (file_restart, 'global', 'fmoist_freq', int (config_flags%fmoist_freq, kind = INT32))
          call Add_netcdf_att (file_restart, 'global', 'fmoist_dt', real (config_flags%fmoist_dt, kind = REAL32))
        end if
        call Add_netcdf_att (file_restart, 'global', 'emis_opt', int (config_flags%emis_opt, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fire_upwinding', int (config_flags%fire_upwinding, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fire_upwinding_reinit', int (config_flags%fire_upwinding_reinit, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fire_lsm_reinit_iter', int (config_flags%fire_lsm_reinit_iter, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fire_viscosity', real (config_flags%fire_viscosity, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'fire_viscosity_bg', real (config_flags%fire_viscosity_bg, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'fire_viscosity_ngp', int (config_flags%fire_viscosity_ngp, kind = INT32))
        call Add_netcdf_att (file_restart, 'global', 'fire_viscosity_band', real (config_flags%fire_viscosity_band, kind = REAL32))
        call Add_netcdf_att (file_restart, 'global', 'reinit_pseudot_coef', real (config_flags%reinit_pseudot_coef, kind = REAL32))
      end if

      call Restart_io_barrier (this)

      call Add_restart_field ('lfn', this%lfn)
      call Add_restart_field ('lfn_hist', this%lfn_hist)
      call Add_restart_field ('lfn_0', this%lfn_0)
      call Add_restart_field ('lfn_1', this%lfn_1)
      call Add_restart_field ('lfn_2', this%lfn_2)
      call Add_restart_field ('lfn_s0', this%lfn_s0)
      call Add_restart_field ('lfn_s1', this%lfn_s1)
      call Add_restart_field ('lfn_s2', this%lfn_s2)
      call Add_restart_field ('lfn_s3', this%lfn_s3)
      call Add_restart_field ('lfn_out', this%lfn_out)
      call Add_restart_field ('tign_g', this%tign_g)
      call Add_netcdf_var_mpi (file_restart, this%cfbm_comm, this%nx, this%ny, &
          this%ifps, this%ifpe, this%jfps, this%jfpe, 'fuel_frac', &
          this%fuel_frac(this%ifps:this%ifpe, this%jfps:this%jfpe))
      call Add_restart_field ('fire_area', this%fire_area)
      call Add_netcdf_var_mpi (file_restart, this%cfbm_comm, this%nx, this%ny, &
          this%ifps, this%ifpe, this%jfps, this%jfpe, 'fuel_frac_burnt_dt', &
          this%fuel_frac_burnt_dt(this%ifps:this%ifpe, this%jfps:this%jfpe))
      call Add_restart_field ('fgrnhfx', this%fgrnhfx)
      call Add_restart_field ('fgrnqfx', this%fgrnqfx)
      call Add_restart_field ('fcanhfx', this%fcanhfx)
      call Add_restart_field ('fcanqfx', this%fcanqfx)
      call Add_restart_field ('flame_length', this%flame_length)
      call Add_restart_field ('ros', this%ros)
      call Add_restart_field ('ros_front', this%ros_front)
      call Add_restart_field ('emis_smoke', this%emis_smoke)
      call Add_restart_field ('fmc_g', this%fmc_g)
      call Add_restart_field ('fuel_load_g', this%fuel_load_g)
      call Add_restart_field ('fuel_time', this%fuel_time)
      call Add_restart_field ('zsf', this%zsf)
      call Add_restart_field ('dzdxf', this%dzdxf)
      call Add_restart_field ('dzdyf', this%dzdyf)
      call Add_restart_field ('nfuel_cat', this%nfuel_cat)
      call Add_restart_field ('uf', this%uf)
      call Add_restart_field ('vf', this%vf)
      call Add_restart_field ('fz0', this%fz0)

      if (config_flags%ideal_opt == 0) then
        call Add_restart_field ('fire_t2', this%fire_t2)
        call Add_restart_field ('fire_q2', this%fire_q2)
        call Add_restart_field ('fire_psfc', this%fire_psfc)
        call Add_restart_field ('fire_rain', this%fire_rain)
        if (config_flags%fmoist_run) then
          call Add_restart_field ('fire_t2_old', this%fire_t2_old)
          call Add_restart_field ('fire_q2_old', this%fire_q2_old)
          call Add_restart_field ('fire_psfc_old', this%fire_psfc_old)
          call Add_restart_field ('fire_rain_old', this%fire_rain_old)
        end if
      end if
      if (config_flags%fmoist_run) then
        if (.not. allocated (this%fmc_param)) call Stop_simulation ('FMC restart write requires allocated fmc_param')
        call this%fmc_param%Add_restart_vars (file_restart, this%cfbm_comm, this%nx, this%ny, &
            this%ifps, this%ifpe, this%jfps, this%jfpe, rank)
      end if

      call Restart_io_barrier (this)

      if (DEBUG_LOCAL) call Print_message ('Leaving Write_restart...')

    contains

      subroutine Add_restart_field (var_name, var)

        implicit none

        character (len = *), intent (in) :: var_name
        real, dimension(this%ifms:this%ifme, this%jfms:this%jfme), intent (in) :: var


        call Add_netcdf_var_mpi (file_restart, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
            var_name, var(this%ifps:this%ifpe, this%jfps:this%jfpe))

      end subroutine Add_restart_field

    end subroutine Write_restart

  end submodule state_restart_submod
