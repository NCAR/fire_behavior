  module state_mod

    use, intrinsic :: iso_fortran_env, only : REAL32, REAL64, INT64

#ifdef DM_PARALLEL
    use mpi
#endif

    use constants_mod, only : PI
    use datetime_mod, only : datetime_t
    use fire_clock_mod, only : fire_clock_t, Check_and_advance_event, Calc_next_event_step
    use fmc_mod, only : fmc_t
    use fuel_mod, only : fuel_t, FUEL_SCOTT_BURGAN
    use geogrid_mod, only : geogrid_t
    use ignition_line_mod, only : ignition_line_t
    use interp_mod, only : VINTERP_WINDS_FROM_3D_WINDS, VINTERP_WINDS_FROM_10M_WINDS
    use namelist_mod, only : namelist_t
    use netcdf_mod, only : Create_netcdf_file, Add_netcdf_dim, Add_netcdf_var, Add_netcdf_var_mpi, &
        NAME_DIM_X, NAME_DIM_Y, NF90_FILL_FLOAT
    use proj_lc_mod, only : proj_lc_t
    use ros_mod, only : ros_t
    use stderrout_mod, only : Stop_simulation, Print_message
    use tiles_mod, only : Calc_tiles_dims
    use wrfdata_mod, only : wrfdata_t, G, RERADIUS
    use mpi_mod, only : Calc_tasks_in_x_and_y, Calc_patch_dims, Distribute_var2d, Print_cart_info, topology_dim_order

    implicit none

    private

    public :: lfn_diag_t, state_fire_t, N_POINTS_IN_HALO, Init_event_clock

    integer, parameter :: INIT_MODE_NONE = 0, INIT_MODE_GEOGRID = 1, INIT_MODE_WRF = 2, INIT_MODE_IDEAL = 3, INIT_MODE_RESTART = 4

    integer, parameter :: N_POINTS_IN_HALO = 5, N_DIMS = 2
    logical, dimension(2), parameter :: PERIODS = [ .false., .false. ]
    logical, parameter :: REORDER = .true. ! Allow MPI recording tasks for performance

    type :: lfn_diag_t
      logical :: enabled = .false.
      real, dimension(:, :), allocatable :: grad_norm_ls ! propagation-stage level-set gradient norm
      real, dimension(:, :), allocatable :: grad_norm_reinit ! reinitialization-stage level-set gradient norm
      real, dimension(:, :), allocatable :: lfn_tend ! total level-set tendency at the final Runge-Kutta stage
      real, dimension(:, :), allocatable :: lfn_pre_reinit ! level-set field before reinitialization
      real, dimension(:, :), allocatable :: lfn_post_reinit ! level-set field after reinitialization
      real, dimension(:, :), allocatable :: rs_interface_mask ! frozen Russo-Smereka interface ring used for pinning
      real, dimension(:, :), allocatable :: rs_distance ! frozen subcell Russo-Smereka distance on the pinned ring
      real, dimension(:, :), allocatable :: active_front_mask ! exact exterior-connected fire-front mask
      real, dimension(:, :), allocatable :: barrier_contact_front_mask ! burned interface excluded from the active front
      real, dimension(:, :), allocatable :: band_mask ! diagnostic band around the inferred or exact fire front
      real, dimension(:, :), allocatable :: ros_lfn_error_front ! kinematic ROS residual within the diagnostic front band
    contains
      procedure :: Allocate_vars => Allocate_lfn_diag_vars
    end type lfn_diag_t

    type :: state_fire_t
      integer :: ifds, ifde, jfds, jfde, kfds, kfde, ifms, ifme, jfms, jfme, kfms, kfme, &
                 ifts, ifte, jfts, jfte, kfts, kfte, ifps, ifpe, jfps, jfpe, kfps, kfpe
      real :: dx = 200.0 , dy = 200.0
      real :: dt = 2.0              ! "TEMPORAL RESOLUTION"      "SECONDS"
      integer :: itimestep = 0
      integer :: num_tiles = 1
      type (datetime_t) :: datetime_start, datetime_end, datetime_now, datetime_next_output, datetime_next_atm_update
      ! The restart file stores the ratio. Event steps are rebuilt from the original epoch.
      type (fire_clock_t) :: clock
      integer :: output_step_interval = -1, atm_step_interval = -1, final_step = 0
      integer (INT64) :: next_output_step = huge (0_INT64), next_atm_step = 0_INT64

      real, dimension(:, :), allocatable :: uf ! W-E winds used in fire module
      real, dimension(:, :), allocatable :: vf ! S-N winds used in fire module
      real, dimension(:, :), allocatable :: zsf    ! terrain height
      real, dimension(:, :), allocatable :: dzdxf  ! terrain grad
      real, dimension(:, :), allocatable :: dzdyf  ! terrain grad
      real, dimension(:, :), allocatable :: fmc_g  ! fuel moisture, ground
      real, dimension(:, :), allocatable :: lfn    ! "level function" "1"
      real, dimension(:, :), allocatable :: lfn_hist ! "level function history" "1"
      real, dimension(:, :), allocatable :: lfn_0 ! "level function for time integration, step 0" "1"
      real, dimension(:, :), allocatable :: lfn_1 ! "level function for time integration, step 1" "1"
      real, dimension(:, :), allocatable :: lfn_2 ! "level function for time integration, step 2" "1"
      real, dimension(:, :), allocatable :: lfn_s0 ! "level set sign function from LSM integration" "1"
      real, dimension(:, :), allocatable :: lfn_s1 ! "level set function for reinitialization integration" "1"
      real, dimension(:, :), allocatable :: lfn_s2 ! "level set function for reinitialization integration" "1"
      real, dimension(:, :), allocatable :: lfn_s3 ! "level set function for reinitialization integration" "1"
      real, dimension(:, :), allocatable :: lfn_out
      real, dimension(:, :), allocatable :: fuel_load_g ! Initial dry surface fuel load [kg m-2]
      real, dimension(:, :), allocatable :: flame_length ! "fire flame length" "m"
      real, dimension(:, :), allocatable :: ros_front ! Spread rate in partially burned cells [m s-1].
      real, dimension(:, :), allocatable :: tign_g ! "ignition time on ground" "s"
      ! Retain small consumption increments when subtracting nearly-one fractions.
      real(REAL64), dimension(:, :), allocatable :: fuel_frac ! "fuel remaining" "1"
      real, dimension(:, :), allocatable :: fire_area ! "fraction of cell area on fire" "1"
      real, dimension(:, :), allocatable :: fire_area_change_rate ! change in burned-area fraction per second "s-1"
      real(REAL64), dimension(:, :), allocatable :: fuel_frac_burnt_dt ! "fraction of fuel burnt on current dt" "-"
      real, dimension(:, :), allocatable :: fgrnhfx ! "heat flux from ground fire" "W/m^2"
      real, dimension(:, :), allocatable :: fgrnqfx ! "moisture flux from ground fire" "W/m^2"
      real, dimension(:, :), allocatable :: fcanhfx ! "heat flux from crown fire" "W/m^2"
      real, dimension(:, :), allocatable :: fcanqfx ! "moisture flux from crown fire" "W/m^2"
      real, dimension(:, :), allocatable :: ros ! "rate of spread" "m/s"
      real, dimension(:, :), allocatable :: lats   ! "latitude of midpoints of fire cells" "degrees"
      real, dimension(:, :), allocatable :: lons   ! "longitude of midpoints of fire cells" "degrees"
      real, dimension(:, :), allocatable :: lats_c ! "latitude of corners of fire cells" "degrees"
      real, dimension(:, :), allocatable :: lons_c ! "longitude of corners of fire cells" "degrees"
      real, dimension(:, :), allocatable :: fz0 ! "roughness length of fire cells" "m"
      ! External classification remains unchanged in outputs and restarts.
      real, dimension(:, :), allocatable :: nfuel_cat
      ! Validated table rows for physics; several external NB codes share one row.
      integer, dimension(:, :), allocatable :: fuel_index
      real, dimension(:, :), allocatable :: fuel_time ! "fuel"
      real, dimension(:, :), allocatable :: emis_smoke
      type (lfn_diag_t) :: lfn_diag

      class (fuel_t), allocatable :: fuels
      class (ros_t), allocatable :: ros_param
      type (ignition_line_t) :: ignition_lines
      class (fmc_t), allocatable :: fmc_param
      type (proj_lc_t) :: proj

        ! New vars defined on fire grid for NUOPC coupling
      real, dimension(:, :), allocatable :: fire_psfc       ! "Surface Pressure"  "Pa"
      real, dimension(:, :), allocatable :: fire_rain       ! "Accumulated total rain"  "mm"
      real, dimension(:, :), allocatable :: fire_t2         ! "TEMP at 2 M"       "K"
      real, dimension(:, :), allocatable :: fire_q2         ! "Value of 2m specific humidity" "kg/kg"
      real, dimension(:, :), allocatable :: fire_rh_fire    ! "relative humidity, diagnostics" ""
      real, dimension(:, :), allocatable :: fire_psfc_old   ! "Surface Pressure, previous value"  "Pa"
      real, dimension(:, :), allocatable :: fire_rain_old   ! "Accumulated total rain, previous value"  "mm"
      real, dimension(:, :), allocatable :: fire_t2_old     ! "TEMP at 2 M, previous value"       "K"
      real, dimension(:, :), allocatable :: fire_q2_old     ! "Value of 2m specific humidity, previous value" "kg/kg"

      integer, dimension(:), allocatable :: i_start, i_end, j_start, j_end

      real :: unit_fxlong, unit_fxlat
      integer :: nx ! "number of longitudinal grid points" "1"
      integer :: ny ! "number of latitudinal grid points" "1"
      real :: cen_lat, cen_lon
      logical :: real_perim_initialized = .false.

        ! Output
      integer :: output_level
      integer :: restart_step_interval = -1
      logical :: is_restart_output_initialized = .false.
        ! Resolved initialization path; supplied grid data can override ideal_opt.
      integer :: init_mode = INIT_MODE_NONE
      logical :: fire_perimeter_ignited = .false.

        ! For MPI tasks
      integer :: cfbm_comm ! The MPI communicator before the domain decomposition
      logical :: is_cfbm_comm_set = .false.
      integer :: cart_comm ! The MPI communicator with the domain decomposition
      integer :: ntasks ! Number of MPI tasks
      integer :: px, py ! Number of MPI tasks in X and Y, respectively
    contains
      procedure, public :: Allocate_vars => Allocate_vars
      procedure, public :: Apply_wafs => Apply_wafs
      procedure, public :: Check_model_clock => Check_model_clock
      procedure, public :: Handle_output => Handle_output
      procedure, public :: Handle_restart => Handle_restart
      procedure, public :: Handle_wrfdata_update => Handle_wrfdata_update
      procedure, public :: Init_fuel_vars => Init_fuel_vars
      procedure, public :: Initialization => Init_domain
      procedure, public :: Init_ignition_lines => Init_ignition_lines
      procedure, public :: Init_fire_perimeter => Init_fire_perimeter
      procedure, public :: Ignite_fire_perimeter => Ignite_fire_perimeter
      procedure :: Init_latlons => Init_latlons
      procedure :: Init_tiles => Init_tiles
      procedure :: Init_tiles_in_wrf => Init_tiles_in_wrf
      procedure :: Interpolate_vars_atm_to_fire => Interpolate_vars_atm_to_fire
      procedure, public :: Print => Print_domain ! private
      procedure, public :: Print_tiles => Print_tiles
      procedure, public :: Read_restart => Read_restart
      procedure, public :: Save_state => Save_state
      procedure, public :: Set_vars_to_default => Set_vars_to_default
      procedure, public :: Set_mpi_comm_cfbm => Set_mpi_comm_cfbm
      procedure, public :: Initialize_timekeeping
      procedure, public :: Update_current_datetime
      procedure, public :: Set_event_schedule
      procedure, public :: Check_and_advance_atm_event
      procedure, public :: Write_restart => Write_restart
    end type state_fire_t

    interface
      module function Build_restart_file_name (restart_datetime) result (file_restart)
        character (len = *), intent (in) :: restart_datetime
        character (len = :), allocatable :: file_restart
      end function Build_restart_file_name

      module subroutine Init_restart_dimensions (this, restart_file, ids0, ide0, jds0, jde0, ips, ipe, jps, jpe)
        class (state_fire_t), intent (in out) :: this
        character (len = *), intent (in) :: restart_file
        integer, intent (out) :: ids0, ide0, jds0, jde0, ips, ipe, jps, jpe
      end subroutine Init_restart_dimensions

      module subroutine Init_restart_projection (this, restart_file, proj)
        class (state_fire_t), intent (in out) :: this
        character (len = *), intent (in) :: restart_file
        type (proj_lc_t), intent (out) :: proj
      end subroutine Init_restart_projection

      module subroutine Read_restart_static_fields (this, restart_file)
        class (state_fire_t), intent (in out) :: this
        character (len = *), intent (in) :: restart_file
      end subroutine Read_restart_static_fields

      module subroutine Read_restart (this, config_flags)
        class (state_fire_t), intent (in out) :: this
        type (namelist_t), intent (in) :: config_flags
      end subroutine Read_restart

      module subroutine Handle_restart (this, config_flags, initialize)
        class (state_fire_t), intent (in out) :: this
        type (namelist_t), intent (in) :: config_flags
        logical, intent (in), optional :: initialize
      end subroutine Handle_restart

      module subroutine Write_restart (this, config_flags)
        class (state_fire_t), intent (in) :: this
        type (namelist_t), intent (in) :: config_flags
      end subroutine Write_restart
    end interface

  contains

    subroutine Allocate_lfn_diag_vars (this, ifms, ifme, jfms, jfme)

      implicit none

      class (lfn_diag_t), intent (in out) :: this
      integer, intent (in) :: ifms, ifme, jfms, jfme


      if (.not. this%enabled) return

      allocate (this%grad_norm_ls(ifms:ifme, jfms:jfme))
      allocate (this%grad_norm_reinit(ifms:ifme, jfms:jfme))
      allocate (this%lfn_tend(ifms:ifme, jfms:jfme))
      allocate (this%lfn_pre_reinit(ifms:ifme, jfms:jfme))
      allocate (this%lfn_post_reinit(ifms:ifme, jfms:jfme))
      allocate (this%rs_interface_mask(ifms:ifme, jfms:jfme))
      allocate (this%rs_distance(ifms:ifme, jfms:jfme))
      allocate (this%active_front_mask(ifms:ifme, jfms:jfme))
      allocate (this%barrier_contact_front_mask(ifms:ifme, jfms:jfme))
      allocate (this%band_mask(ifms:ifme, jfms:jfme))
      allocate (this%ros_lfn_error_front(ifms:ifme, jfms:jfme))

      this%grad_norm_ls = 0.0
      this%grad_norm_reinit = 0.0
      this%lfn_tend = 0.0
      this%lfn_pre_reinit = 0.0
      this%lfn_post_reinit = 0.0
      this%rs_interface_mask = 0.0
      this%rs_distance = 0.0
      this%active_front_mask = 0.0
      this%barrier_contact_front_mask = 0.0
      this%band_mask = 0.0
      this%ros_lfn_error_front = 0.0

    end subroutine Allocate_lfn_diag_vars

    subroutine Allocate_vars (this, ifms, ifme, jfms, jfme)

      implicit none

      class (state_fire_t), intent(in out) :: this
      integer, intent (in) :: ifms, ifme, jfms, jfme


      allocate (this%uf(ifms:ifme, jfms:jfme))
      allocate (this%vf(ifms:ifme, jfms:jfme))
      allocate (this%fmc_g(ifms:ifme, jfms:jfme))
      allocate (this%lfn(ifms:ifme, jfms:jfme))
      allocate (this%lfn_hist(ifms:ifme, jfms:jfme))
      allocate (this%lfn_0(ifms:ifme, jfms:jfme))
      allocate (this%lfn_1(ifms:ifme, jfms:jfme))
      allocate (this%lfn_2(ifms:ifme, jfms:jfme))
      allocate (this%lfn_s0(ifms:ifme, jfms:jfme))
      allocate (this%lfn_s1(ifms:ifme, jfms:jfme))
      allocate (this%lfn_s2(ifms:ifme, jfms:jfme))
      allocate (this%lfn_s3(ifms:ifme, jfms:jfme))
      allocate (this%lfn_out(ifms:ifme, jfms:jfme))
      allocate (this%fuel_load_g(ifms:ifme, jfms:jfme))
      allocate (this%flame_length(ifms:ifme, jfms:jfme))
      allocate (this%ros_front(ifms:ifme, jfms:jfme), source=0.0)
      allocate (this%tign_g(ifms:ifme, jfms:jfme))
      allocate (this%fuel_frac(ifms:ifme, jfms:jfme))
      allocate (this%fire_area(ifms:ifme, jfms:jfme))
      allocate (this%fire_area_change_rate(ifms:ifme, jfms:jfme))
      allocate (this%fuel_frac_burnt_dt(ifms:ifme, jfms:jfme))
      allocate (this%fgrnhfx(ifms:ifme, jfms:jfme))
      allocate (this%fgrnqfx(ifms:ifme, jfms:jfme))
      allocate (this%fcanhfx(ifms:ifme, jfms:jfme))
      allocate (this%fcanqfx(ifms:ifme, jfms:jfme))
      allocate (this%ros(ifms:ifme, jfms:jfme))
      allocate (this%fz0(ifms:ifme, jfms:jfme))
      allocate (this%fuel_time(ifms:ifme, jfms:jfme))
      allocate (this%fire_psfc(ifms:ifme, jfms:jfme))
      allocate (this%fire_rain(ifms:ifme, jfms:jfme))
      allocate (this%fire_t2(ifms:ifme, jfms:jfme))
      allocate (this%fire_q2(ifms:ifme, jfms:jfme))
      allocate (this%fire_rh_fire(ifms:ifme, jfms:jfme))
      allocate (this%fire_psfc_old(ifms:ifme, jfms:jfme))
      allocate (this%fire_rain_old(ifms:ifme, jfms:jfme))
      allocate (this%fire_t2_old(ifms:ifme, jfms:jfme))
      allocate (this%fire_q2_old(ifms:ifme, jfms:jfme))
      allocate (this%zsf(ifms:ifme, jfms:jfme))
      allocate (this%dzdxf(ifms:ifme, jfms:jfme))
      allocate (this%dzdyf(ifms:ifme, jfms:jfme))
      allocate (this%nfuel_cat(ifms:ifme, jfms:jfme))
      allocate (this%fuel_index(ifms:ifme, jfms:jfme))
      allocate (this%emis_smoke(ifms:ifme, jfms:jfme))
      call this%lfn_diag%Allocate_vars (ifms, ifme, jfms, jfme)

      this%fire_area_change_rate = 0.0

    end subroutine Allocate_vars

    subroutine Apply_wafs (this)

      implicit none

      class (state_fire_t), intent(in out) :: this

      integer :: i, j, ij, ifts, ifte, jfts, jfte
      real :: waf


      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, i, j, ifts, ifte, jfts, jfte, waf)
      do ij = 1, this%num_tiles
        ifts = this%i_start(ij)
        ifte = this%i_end(ij)
        jfts = this%j_start(ij)
        jfte = this%j_end(ij)

        do j = jfts, jfte
          do i = ifts, ifte
            waf = this%fuels%waf(this%fuel_index(i, j))
            this%uf(i, j) = waf * this%uf(i, j)
            this%vf(i, j) = waf * this%vf(i, j)
          end do
        end do
      end do
      !$OMP END PARALLEL DO

    end subroutine Apply_wafs


    subroutine Check_model_clock (this)

      implicit none

      class (state_fire_t), intent (in) :: this

      type (datetime_t) :: datetime_check


      datetime_check = this%clock%Get_datetime_at_step (this%datetime_start, int (this%itimestep, INT64))
      if (datetime_check /= this%datetime_now) call Stop_simulation ('Model clock is inconsistent with itimestep and dt')

    end subroutine Check_model_clock

    subroutine Handle_output (this, config_flags)

      implicit none

      class (state_fire_t), intent(in out) :: this
      ! WRF hosts still pass the namelist. The initialized schedule owns the cadence.
      type (namelist_t), intent (in), optional :: config_flags

      logical, parameter :: DEBUG_LOCAL = .false.

      if (Check_and_advance_event (this%itimestep, this%next_output_step, this%output_step_interval)) then
        if (DEBUG_LOCAL) call Print_message ('Writing output...')
        call this%Save_state ()
        this%datetime_next_output = this%clock%Get_datetime_at_step (this%datetime_start, this%next_output_step)
      end if

    end subroutine Handle_output

    subroutine Handle_wrfdata_update (this, wrf, config_flags)

      implicit none

      class (state_fire_t), intent(in out) :: this
      type (namelist_t), intent (in) :: config_flags
      type (wrfdata_t), intent (in out) :: wrf

      logical, parameter :: DEBUG_LOCAL = .false.


      if (DEBUG_LOCAL) call Print_message ('Entering Handle_wrfdata_update...')

      If_update_atm: if (this%Check_and_advance_atm_event ()) then
        if (DEBUG_LOCAL) call Print_message ('  Updating WRF atm state...')
        if (DEBUG_LOCAL) call this%datetime_now%Print_datetime ()

        call wrf%Update_atm_state (this%datetime_now, config_flags)

        if (DEBUG_LOCAL) call Print_message ('  Interpolating WRF vars...')
        call this%Interpolate_vars_atm_to_fire (wrf, config_flags)

      end if If_update_atm

      if (DEBUG_LOCAL) call Print_message ('Leaving Handle_wrfdata_update...')

    end subroutine Handle_wrfdata_update

    subroutine Init_domain (this, config_flags, geogrid, &
                            ifds, ifde, ifms, ifme, ifps, ifpe, &
                            jfds, jfde, jfms, jfme, jfps, jfpe, &
                            kfds, kfde, kfms, kfme, kfps, kfpe, &
                            kfts, kfte, ide, jde, &
                            cen_lat, cen_lon, truelat1, truelat2, stand_lon, &
                            dx, dy, sr_x, sr_y, nfuel_cat, zsf, dzdxf, dzdyf)


      implicit none

      class (state_fire_t), intent(in out) :: this
      type (namelist_t), intent (in) :: config_flags
      type (geogrid_t), intent (in out), optional :: geogrid
      integer, intent (in), optional :: ifds, ifde, ifms, ifme, ifps, ifpe, &
                                        jfds, jfde, jfms, jfme, jfps, jfpe, &
                                        kfds, kfde, kfms, kfme, kfps, kfpe, &
                                        kfts, kfte, sr_x, sr_y, ide, jde
      real, intent (in), optional :: cen_lat, cen_lon, truelat1, truelat2, stand_lon, dx, dy
      real, dimension(:, :), intent (in), optional :: nfuel_cat, zsf, dzdxf, dzdyf

      type (datetime_t) :: datetime_restart
      type (proj_lc_t) :: proj
      logical, parameter :: DEBUG_LOCAL = .false.
      logical :: has_wrf_metadata
      integer :: ids0, ide0, jds0, jde0, i, j, px, py, ntasks, ierr, cart_comm, rank, ips, ipe, jps, jpe, &
          is_lfn_init_allocated
      integer, dimension(2) :: coords
      character (len = 300) :: msg
      character (len = :), allocatable :: file_restart


      if (DEBUG_LOCAL) call Print_message ('Entering Init_domain...')

      has_wrf_metadata = present (ifds) .and. present (ifde) .and. present (ifms) .and. present (ifme) .and. &
          present (ifps) .and. present (ifpe) .and. present (jfds) .and. present (jfde) .and. present (jfms) .and. &
          present (jfme) .and. present (jfps) .and. present (jfpe) .and. present (kfds) .and. present (kfde) .and. &
          present (kfms) .and. present (kfme) .and. present (kfps) .and. present (kfpe) .and. present (kfts) .and. &
          present (kfte) .and. present (ide) .and. present (jde) .and. present (cen_lat) .and. present (cen_lon) .and. &
          present (truelat1) .and. present (truelat2) .and. present (stand_lon) .and. present (dx) .and. present (dy) .and. &
          present (sr_x) .and. present (sr_y) .and. present (nfuel_cat) .and. present (zsf) .and. present (dzdxf) .and. &
          present (dzdyf)

      if (config_flags%ideal_opt == 0 .and. config_flags%restart .and. .not. present (geogrid) .and. &
          .not. has_wrf_metadata) then
        datetime_restart = datetime_t (config_flags%start_year, config_flags%start_month, config_flags%start_day, &
            config_flags%start_hour, config_flags%start_minute, config_flags%start_second)
        file_restart = Build_restart_file_name (datetime_restart%datetime)
      end if

      this%init_mode = INIT_MODE_NONE
      if (config_flags%ideal_opt == 1) this%init_mode = INIT_MODE_IDEAL
      if (present (geogrid)) this%init_mode = INIT_MODE_GEOGRID
      if (allocated (file_restart)) this%init_mode = INIT_MODE_RESTART
      if (has_wrf_metadata) this%init_mode = INIT_MODE_WRF

      if (this%init_mode == INIT_MODE_NONE) &
          call Stop_simulation ('Not enough information to initialize domain')

      ! Resolve the schedule before allocation, perimeter timing or restart loading.
      call this%Initialize_timekeeping (config_flags)

        ! Set dimensions
      if (DEBUG_LOCAL) call Print_message ('  Setting dimensions...')
      Set_dims: select case (this%init_mode)
        case (INIT_MODE_GEOGRID, INIT_MODE_IDEAL, INIT_MODE_RESTART)

          if (this%init_mode == INIT_MODE_GEOGRID) then

            ids0 = geogrid%ifds
            ide0 = geogrid%ifde
            jds0 = geogrid%jfds
            jde0 = geogrid%jfde

#ifdef DM_PARALLEL

            if (.not. this%is_cfbm_comm_set) call Stop_simulation ('The MPI CFBM communicator has not been set')

            call Mpi_comm_size (this%cfbm_comm, ntasks, ierr)
            if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems getting the number of MPI tasks')
            this%ntasks = ntasks

            call Calc_tasks_in_x_and_y (this%ntasks, ide0, jde0, px, py)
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

            call Calc_patch_dims (ide0, jde0, this%px, this%py, coords, ips, ipe, jps, jpe)

              ! Distribute global vars of geogrid from Rank0 to the other tasks
            call Distribute_var2d (geogrid%elevations, ips, ipe, jps, jpe, this%cart_comm)
            call Distribute_var2d (geogrid%dz_dxs, ips, ipe, jps, jpe, this%cart_comm)
            call Distribute_var2d (geogrid%dz_dys, ips, ipe, jps, jpe, this%cart_comm)
            call Distribute_var2d (geogrid%fuel_cats, ips, ipe, jps, jpe, this%cart_comm)

              ! Distribute lfn_init if available
           if (rank == 0 .and. allocated (geogrid%lfn_init)) then
             is_lfn_init_allocated = 1
           else
             is_lfn_init_allocated = 0
           end if
           call MPI_Bcast(is_lfn_init_allocated, 1, MPI_INTEGER, 0, this%cart_comm, ierr)

           if (is_lfn_init_allocated == 1) call Distribute_var2d (geogrid%lfn_init, ips, ipe, jps, jpe, this%cart_comm)

           ! Other atm vars in geogrid derived type that may not be needed: xlat, xlong, xlat_c, xlong_c
#else
            ips = ids0
            ipe = ide0
            jps = jds0
            jpe = jde0
#endif

          else if (this%init_mode == INIT_MODE_IDEAL) then

            ids0 = 1
            ide0 = config_flags%nx
            jds0 = 1
            jde0 = config_flags%ny

#ifdef DM_PARALLEL
            call Mpi_comm_size (this%cfbm_comm, ntasks, ierr)
            if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems getting the number of MPI tasks')
            this%ntasks = ntasks

            call Calc_tasks_in_x_and_y (this%ntasks, config_flags%nx, config_flags%ny, px, py)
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

            call Calc_patch_dims (config_flags%nx, config_flags%ny, this%px, this%py, coords, ips, ipe, jps, jpe)

#else
            ips = ids0
            ipe = ide0
            jps = jds0
            jpe = jde0
#endif
          else if (this%init_mode == INIT_MODE_RESTART) then

            call Init_restart_dimensions (this, trim (file_restart), ids0, ide0, jds0, jde0, ips, ipe, jps, jpe)
          end if 

          this%ifds = ids0
          this%ifde = ide0
          this%ifms = ips - N_POINTS_IN_HALO
          this%ifme = ipe + N_POINTS_IN_HALO
          this%ifps = ips
          this%ifpe = ipe

          this%jfds = jds0
          this%jfde = jde0
          this%jfms = jps - N_POINTS_IN_HALO
          this%jfme = jpe + N_POINTS_IN_HALO
          this%jfps = jps
          this%jfpe = jpe

          this%kfds = 1
          this%kfde = config_flags%kde
          this%kfms = 1
          this%kfme = config_flags%kde
          this%kfps = 1
          this%kfpe = config_flags%kde
          this%kfts = 1
          this%kfte = config_flags%kde

          call this%Init_tiles (config_flags)

        case (INIT_MODE_WRF)
          this%ifds = ifds
          this%ifde = ifde
          this%ifms = ifms
          this%ifme = ifme
          this%ifps = ifps
          this%ifpe = ifpe

          this%jfds = jfds
          this%jfde = jfde
          this%jfms = jfms
          this%jfme = jfme
          this%jfps = jfps
          this%jfpe = jfpe

          this%kfds = kfds
          this%kfde = kfde
          this%kfms = kfms
          this%kfme = kfme
          this%kfps = kfps
          this%kfpe = kfpe
          this%kfts = kfts
          this%kfte = kfte

          call this%Init_tiles_in_wrf (config_flags, sr_x, sr_y)

#ifdef DM_PARALLEL
!          call Mpi_comm_size (this%cfbm_comm, ntasks, ierr)
!          if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems getting the number of MPI tasks in WRF')
!          this%ntasks = ntasks

          this%cart_comm = this%cfbm_comm
            ! Chaning the way halo exchange is done
          topology_dim_order = 1

            ! Debug the topology here
          if (DEBUG_LOCAL) call Print_cart_info (this%cart_comm)
#endif

        case default

          call Stop_simulation ('Not ready to complete fire state initialization 1')

      end select Set_dims

      write (msg, '(a11, 4(a4, i7))') &
          'CFBM Patch:', ' IPS', this%ifps, ' IPE', this%ifpe, ' JPS', this%jfps, ' JPE', this%jfpe
      call Print_message (msg)

      call this%Print_tiles ()

      this%nx = this%ifde
      this%ny = this%jfde
      this%output_level = config_flags%output_level
      this%lfn_diag%enabled = config_flags%lfn_diag == 1

        ! Init memory
      if (DEBUG_LOCAL) call Print_message ('  Allocating memory...')
      call this%Allocate_vars (this%ifms, this%ifme, this%jfms, this%jfme)

        ! Set projection
      if (DEBUG_LOCAL) call Print_message ('  Setting projection...')
      Set_proj: select case (this%init_mode)
        case (INIT_MODE_GEOGRID)
          proj = geogrid%Get_atm_proj ()
          call this%Init_latlons (proj, srx = geogrid%sr_x, sry = geogrid%sr_y)

          this%cen_lat = geogrid%cen_lat
          this%cen_lon = geogrid%cen_lon

          this%dx = geogrid%dx / geogrid%sr_x
          this%dy = geogrid%dy / geogrid%sr_y

        case (INIT_MODE_WRF)
          proj = proj_lc_t (cen_lat = cen_lat , cen_lon = cen_lon, dx = dx, dy = dy, &
            standard_lon = stand_lon, true_lat_1 = truelat1, true_lat_2 = truelat2, nx = ide - 1, ny = jde - 1)
          call this%Init_latlons (proj, srx = sr_x, sry = sr_y)

          this%cen_lat = cen_lat
          this%cen_lon = cen_lon

          this%dx = dx / sr_x
          this%dy = dy / sr_y

        case (INIT_MODE_IDEAL)
          this%dx = config_flags%dx
          this%dy = config_flags%dy

          this%cen_lat = config_flags%cen_lat
          this%cen_lon = config_flags%cen_lon

          proj = proj_lc_t (cen_lat = this%cen_lat , cen_lon = this%cen_lon, dx = this%dx, dy = this%dy, &
              standard_lon = config_flags%stand_lon, true_lat_1 = config_flags%true_lat_1, &
              true_lat_2 = config_flags%true_lat_2, nx = config_flags%nx, ny = config_flags%ny)

          call this%Init_latlons (proj)

        case (INIT_MODE_RESTART)
          call Init_restart_projection (this, trim (file_restart), proj)

        case default
          call Stop_simulation ('Not ready to complete fire state initialization 2')

      end select Set_proj
      this%proj = proj

        ! Init vars
      if (DEBUG_LOCAL) call Print_message ('  Initializing default variables...')
      call this%Set_vars_to_default (config_flags)

      if (DEBUG_LOCAL) call Print_message ('  Setting topo and fuels...')
      Set_topo_fuels: select case (this%init_mode)
        case (INIT_MODE_GEOGRID)
          this%zsf(this%ifps:this%ifpe, this%jfps:this%jfpe) = geogrid%elevations
          this%dzdxf(this%ifps:this%ifpe, this%jfps:this%jfpe) = geogrid%dz_dxs
          this%dzdyf(this%ifps:this%ifpe, this%jfps:this%jfpe) = geogrid%dz_dys
          this%nfuel_cat(this%ifps:this%ifpe, this%jfps:this%jfpe) = geogrid%fuel_cats

          if (config_flags%fire_is_real_perim) then
            if (allocated (geogrid%lfn_init)) then
              call this%Init_fire_perimeter (geogrid%lfn_init, config_flags%fire_ignition_start_time1)
            else
              call Stop_simulation ('Attempting to initialize fire from a supplied perimeter without initialization data')
            end if
          end if

        case (INIT_MODE_WRF)
          this%zsf(this%ifms:this%ifme, this%jfms:this%jfme) = zsf
          this%dzdxf(this%ifms:this%ifme, this%jfms:this%jfme) = dzdxf
          this%dzdyf(this%ifms:this%ifme, this%jfms:this%jfme) = dzdyf
          this%nfuel_cat(this%ifms:this%ifme, this%jfms:this%jfme) = nfuel_cat
          if (config_flags%fire_is_real_perim) &
              !this%lfn_hist(this%ifms:this%ifme, this%jfms:this%jfme) = lfn_hist
              call Stop_simulation ('Not ready to initialize from fire perimeter inside WRF')

        case (INIT_MODE_IDEAL)
          do j = this%jfps, this%jfpe
            do i = this%ifps, this%ifpe
              this%zsf(i, j) = config_flags%elevation + &
                               (i - this%ifds) * config_flags%dz_dx * config_flags%dx + &
                               (j - this%jfds) * config_flags%dz_dy * config_flags%dy
            end do
          end do
          this%dzdxf(this%ifps:this%ifpe, this%jfps:this%jfpe) = config_flags%dz_dx
          this%dzdyf(this%ifps:this%ifpe, this%jfps:this%jfpe) = config_flags%dz_dy
          this%nfuel_cat(this%ifps:this%ifpe, this%jfps:this%jfpe) = config_flags%fuel_cat

          if (config_flags%fire_is_real_perim) &
              call Stop_simulation ('Not ready to initialize from fire perimeter in idealized mode')

        case (INIT_MODE_RESTART)
          call Read_restart_static_fields (this, trim (file_restart))

        case default
          call Stop_simulation ('Not ready to complete fire state initialization 3')

      end select Set_topo_fuels



      if (DEBUG_LOCAL) call this%Print()

      if (DEBUG_LOCAL) call Print_message ('Leaving Init_domain...')

    end subroutine Init_domain

    subroutine Init_fuel_vars (this, moisture)

      implicit none

      class (state_fire_t), intent(in out) :: this
      real, intent (in) :: moisture(:)

      integer :: ij, i, j, ifts, ifte, jfts, jfte, k


      !$OMP PARALLEL DO   &
      !$OMP PRIVATE (ij, i, j, k, ifts, ifte, jfts, jfte)
      do ij = 1, this%num_tiles
        ifts = this%i_start(ij)
        ifte = this%i_end(ij)
        jfts = this%j_start(ij)
        jfte = this%j_end(ij)
        do j = jfts, jfte
          do i = ifts, ifte
            k = this%fuel_index(i, j)
            ! Consumable dry inventory: curing repartitions SB40 components but
            ! must not change this mass or reset the accumulated burn fraction.
            this%fuel_load_g(i, j) = this%fuels%fgi(k)
            this%fmc_g(i, j) = this%fuels%Calc_prescribed_moisture (k, moisture)
            if (k == this%fuels%no_fuel_cat) then
                ! Just what was there before
              this%fuel_time(i, j) = 7.0 / 0.85
            else
                ! set fuel time constant (the e-folding time)
                ! burn time from fuels: weight=1000 => 40% decrease over 10 min
                ! fuel decreases as exp(-t/fuel_time)
                ! exp(-600*0.85/1000) = approx 0.6
              this%fuel_time(i, j) = this%fuels%weight(k) / 0.85
            end if
          end do
        end do
      end do
      !$OMP END PARALLEL DO

    end subroutine Init_fuel_vars

    subroutine Init_ignition_lines (this, config_flags)

      implicit none

      class (state_fire_t), intent (in out) :: this
      type (namelist_t), intent (in) :: config_flags


      call this%ignition_lines%Init (config_flags)

    end subroutine Init_ignition_lines

    subroutine Init_fire_perimeter (this, lfn_initial, activation_time)

      implicit none

      class (state_fire_t), intent (in out) :: this
      real, dimension(:, :), intent (in) :: lfn_initial
      real, intent (in) :: activation_time

      real :: ignition_time
      character (len = 160) :: msg


      ! Check_nml admits only roundoff-sized offsets from a fire-step boundary.
      ! Use that boundary for both initial activation and subsequent ignition.
      ignition_time = anint (activation_time / this%dt) * this%dt
      if (ignition_time /= activation_time) then
        write (msg, '(a,es16.8,a,es16.8)') 'Perimeter ignition requested at ', activation_time, ' s; using ', ignition_time
        call Print_message (msg)
      end if

      if (size (lfn_initial, 1) /= this%ifpe - this%ifps + 1 .or. &
          size (lfn_initial, 2) /= this%jfpe - this%jfps + 1) &
          call Stop_simulation ('Observed perimeter dimensions do not match the local fire patch')

      this%lfn_hist(this%ifps:this%ifpe, this%jfps:this%jfpe) = lfn_initial
      this%fire_perimeter_ignited = .false.
      ! A zero-time perimeter must already be present in the initial output.
      if (ignition_time == 0.0) call this%Ignite_fire_perimeter (0.0)

    end subroutine Init_fire_perimeter

    subroutine Ignite_fire_perimeter (this, activation_time)

      implicit none

      class (state_fire_t), intent (in out) :: this
      real, intent (in) :: activation_time


      if (this%fire_perimeter_ignited) return

      this%lfn(this%ifps:this%ifpe, this%jfps:this%jfpe) = &
          this%lfn_hist(this%ifps:this%ifpe, this%jfps:this%jfpe)
      where (this%lfn(this%ifps:this%ifpe, this%jfps:this%jfpe) <= 0.0)
        this%tign_g(this%ifps:this%ifpe, this%jfps:this%jfpe) = activation_time
      end where
      this%fire_perimeter_ignited = .true.

    end subroutine Ignite_fire_perimeter

    subroutine Init_latlons (this, proj, srx, sry)

      implicit none

      class (state_fire_t), intent (in out) :: this
      type (proj_lc_t), intent(in) :: proj
      integer, optional :: srx, sry

      real, parameter :: OFFSET = 0.5
      integer :: i, j, sr_x, sr_y, iend, jend
      real :: i_atm, j_atm, offset_corners_x, offset_corners_y


      if (present (srx) .and. present (sry)) then
        sr_x = srx
        sr_y = sry
      else
        sr_x = 1
        sr_y = 1
      end if

      allocate (this%lons(this%ifms:this%ifme, this%jfms:this%jfme))
      allocate (this%lats(this%ifms:this%ifme, this%jfms:this%jfme))

      iend = this%ifpe + 1
      jend = this%jfpe + 1

      allocate (this%lons_c(this%ifps:iend, this%jfps:jend))
      allocate (this%lats_c(this%ifps:iend, this%jfps:jend))

      offset_corners_x = (1.0 / real (sr_x)) / 2.0
      offset_corners_y = (1.0 / real (sr_y)) / 2.0

      do j = this%jfps, this%jfpe
        do i = this%ifps, this%ifpe
          i_atm = (i - OFFSET) / sr_x + OFFSET
          j_atm = (j - OFFSET) / sr_y + OFFSET
          call proj%Calc_latlon (i = i_atm, j = j_atm, lat = this%lats(i, j), lon = this%lons(i, j))
          call proj%Calc_latlon (i = i_atm - offset_corners_x, j = j_atm - offset_corners_y, &
              lat = this%lats_c(i, j), lon = this%lons_c(i, j))
        end do
      end do

        ! Right hand side of the patch
      do j = this%jfps, this%jfpe
        i_atm = (this%ifde - OFFSET) / sr_x + OFFSET
        j_atm = (j - OFFSET) / sr_y + OFFSET
        call proj%Calc_latlon (i = i_atm + offset_corners_x, j = j_atm - offset_corners_y, &
            lat = this%lats_c(iend, j), lon = this%lons_c(iend, j))
      end do

        ! Top of the patch
      do i = this%ifps, this%ifpe
        i_atm = (i - OFFSET) / sr_x + OFFSET
         j_atm = (this%jfde - OFFSET) / sr_y + OFFSET
        call proj%Calc_latlon (i = i_atm - offset_corners_x, j = j_atm + offset_corners_y, &
            lat = this%lats_c(i, jend), lon = this%lons_c(i, jend))
      end do

        ! top right corner
      i_atm = (this%ifpe - OFFSET) / sr_x + OFFSET
      j_atm = (this%jfpe - OFFSET) / sr_y + OFFSET
      call proj%Calc_latlon (i = i_atm + offset_corners_x, j = j_atm + offset_corners_y, &
          lat = this%lats_c(iend, jend), lon = this%lons_c(iend, jend))

    end subroutine Init_latlons

    subroutine Init_tiles (this, config_flags)

      implicit none

      class (state_fire_t), intent(in out) :: this
      type (namelist_t), intent (in) :: config_flags


      this%num_tiles = config_flags%num_tiles
      call Calc_tiles_dims (this%ifps, this%ifpe, this%jfps, this%jfpe, this%num_tiles, config_flags%tile_strategy, &
          this%i_start, this%i_end, this%j_start, this%j_end)

      if (this%num_tiles /= config_flags%num_tiles) then
        call Stop_simulation ('Not able to use the number of tiles specified')
      end if

    end subroutine Init_tiles

    subroutine Init_tiles_in_wrf (this, config_flags, sr_x, sr_y)

      implicit none

      class (state_fire_t), intent(in out) :: this
      type (namelist_t), intent (in) :: config_flags
      integer, intent (in) :: sr_x, sr_y

      integer :: ips, ipe, jps, jpe, ij


      this%num_tiles = config_flags%num_tiles
      ips = (this%ifps - 1) / sr_x + 1
      ipe = this%ifpe / sr_x
      jps = (this%jfps - 1) / sr_y + 1
      jpe = this%jfpe / sr_y
      call Calc_tiles_dims (ips, ipe, jps, jpe, this%num_tiles, config_flags%tile_strategy, &
          this%i_start, this%i_end, this%j_start, this%j_end)

      if (this%num_tiles /= config_flags%num_tiles) then
        call Stop_simulation ('Not able to use the number of tiles specified')
      end if

      do ij = 1, this%num_tiles
        this%i_start(ij) = this%i_start(ij) * sr_x - sr_x + 1
        this%i_end(ij) = this%i_end(ij) * sr_x
        this%j_start(ij) = this%j_start(ij) * sr_y - sr_y + 1
        this%j_end(ij) = this%j_end(ij) * sr_y
      end do

    end subroutine Init_tiles_in_wrf

    subroutine Interpolate_vars_atm_to_fire (this, wrf, config_flags)

      implicit none

      class (state_fire_t), intent(in out) :: this
      type (wrfdata_t), intent(in out) :: wrf
      type (namelist_t), intent (in) :: config_flags

      integer :: i, j


      if (.not. allocated (this%lats) .or. .not. allocated (this%lons)) &
          call Stop_simulation ('Init lats/lons before calling hinterp atm variables')

      ! The vertical wind profile uses roughness interpolated to the fire grid.
      call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
          this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
          'z0', config_flags%hinterp_opt, this%fz0)

      select case (config_flags%wind_vinterp_opt)
        case (VINTERP_WINDS_FROM_3D_WINDS)
          call wrf%Interp_winds2grid (this%lats, this%lons, this%fz0, this%ifms, this%ifme, this%jfms, this%jfme, &
              this%ifps, this%ifpe, this%jfps, this%jfpe, this%num_tiles, &
              this%i_start, this%i_end, this%j_start, this%j_end, config_flags, this%uf, this%vf)

        case (VINTERP_WINDS_FROM_10M_WINDS)
          ! Map the loaded 10 m winds directly, then apply fuel wind adjustment.
          call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
              this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
              'u10', config_flags%hinterp_opt, this%uf)

          call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
              this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
              'v10', config_flags%hinterp_opt, this%vf)

          call this%Apply_wafs ()
          call wrf%Destroy_u10 ()
          call wrf%Destroy_v10 ()

        case default
          call Stop_simulation ('Error: wrong wind_vinterp_opt')

      end select

      call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
          this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
          't2', config_flags%hinterp_opt, this%fire_t2)

      call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
          this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
          'q2', config_flags%hinterp_opt, this%fire_q2)

      call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
          this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
          'psfc', config_flags%hinterp_opt, this%fire_psfc)

      call wrf%Interp_var2grid (this%lats, this%lons, this%ifms, this%ifme, this%jfms, this%jfme, &
          this%num_tiles, this%i_start, this%i_end, this%j_start, this%j_end, &
          'rain', config_flags%hinterp_opt, this%fire_rain)

      call wrf%Destroy_z0 ()

    end subroutine Interpolate_vars_atm_to_fire

    subroutine Print_domain (this)

      use, intrinsic :: iso_fortran_env, only : OUTPUT_UNIT

      implicit none

      class (state_fire_t), intent(in out) :: this


      write (OUTPUT_UNIT, *) ''

      write (OUTPUT_UNIT, *) 'ifds = ', this%ifds, 'ifde = ', this%ifde
      write (OUTPUT_UNIT, *) 'jfds = ', this%jfds, 'jfde = ', this%jfde
      write (OUTPUT_UNIT, *) 'kfds = ', this%kfds, 'kfde = ', this%kfde

      write (OUTPUT_UNIT, *) 'ifms = ', this%ifms, 'ifme = ', this%ifme
      write (OUTPUT_UNIT, *) 'jfms = ', this%jfms, 'jfme = ', this%jfme
      write (OUTPUT_UNIT, *) 'kfms = ', this%kfms, 'kfme = ', this%kfme

      write (OUTPUT_UNIT, *) 'ifps = ', this%ifps, 'ifpe = ', this%ifpe
      write (OUTPUT_UNIT, *) 'jfps = ', this%jfps, 'jfpe = ', this%jfpe
!      write (OUTPUT_UNIT, *) 'kfps = ', this%kfps, 'kfpe = ', this%kfpe

!      write (OUTPUT_UNIT, *) 'ifts = ', this%ifts, 'ifte = ', this%ifte
!      write (OUTPUT_UNIT, *) 'jfts = ', this%jfts, 'jfte = ', this%jfte
      write (OUTPUT_UNIT, *) 'kfts = ', this%kfts, 'kfte = ', this%kfte

      write (OUTPUT_UNIT, *) ''

    end subroutine Print_domain

    subroutine Print_tiles (this)

      implicit none

      class (state_fire_t), intent(in) :: this

      integer :: ij
      character (len = 300) :: msg


      do ij = 1, this%num_tiles
        write (msg, '(a10, 1x, i3, a4, i7, a4, i7, a4, i7, a4, i7)') &
            'CFBM TILE', ij, ' IS', this%i_start(ij), ' IE', this%i_end(ij), ' JS', this%j_start(ij), ' JE', this%j_end(ij)
        call Print_message (trim (msg))
      end do

    end subroutine Print_tiles

    subroutine Save_state (this)

      implicit none

      class (state_fire_t), intent (in) :: this

      character (len = :), allocatable :: file_output
      integer :: rank, ierr
      logical, parameter :: DEBUG_LOCAL = .false.


      if (DEBUG_LOCAL) call Print_message ('Entering Save_state...')

#ifdef DM_PARALLEL
      call Mpi_comm_rank (this%cfbm_comm, rank, ierr)
      if (ierr /= MPI_SUCCESS) call Stop_simulation ('Problems with Mpi_comm_rank ')
#else
      rank = 0
#endif

      if (DEBUG_LOCAL) call Print_message ('  Creating output file...')
      file_output='fire_output_'//this%datetime_now%datetime//'.nc'
      if (rank == 0) then
        call Create_netcdf_file (file_name = file_output)

        call Add_netcdf_dim (file_output, NAME_DIM_X, this%nx)
        call Add_netcdf_dim (file_output, NAME_DIM_Y, this%ny)
      end if

      if (DEBUG_LOCAL) call Print_message ('  Saving variables...')
      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'lats', &
          this%lats(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'degrees_north', 'fire-grid cell-center latitude')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'lons', &
          this%lons(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'degrees_east', 'fire-grid cell-center longitude')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fgrnhfx', &
          this%fgrnhfx(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'W m-2', 'ground fire sensible heat flux')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fgrnqfx', &
          this%fgrnqfx(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'W m-2', 'ground fire latent heat flux')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fire_area', &
          this%fire_area(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, '1', 'fire-area fraction within cell')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fuel_frac_burnt_dt', &
          real(this%fuel_frac_burnt_dt(this%ifps:this%ifpe, this%jfps:this%jfpe), REAL32), NF90_FILL_FLOAT, '1', &
          'fuel fraction burned during current fire timestep')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fuel_frac', &
          real(this%fuel_frac(this%ifps:this%ifpe, this%jfps:this%jfpe), REAL32), NF90_FILL_FLOAT, '1', 'remaining fuel fraction')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'emis_smoke', &
          this%emis_smoke(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'kg m-2', &
          'fire particulate emissions per cell area during current timestep')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fire_t2', &
          this%fire_t2(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'K', 'air temperature at 2 m')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fire_q2', &
          this%fire_q2(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'kg kg-1', &
          'water-vapor mixing ratio at 2 m (legacy variable name)')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fire_psfc', &
          this%fire_psfc(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'Pa', 'surface air pressure')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fire_rain', &
          this%fire_rain(this%ifps:this%ifpe, this%jfps:this%jfpe), fill_value=NF90_FILL_FLOAT, &
          long_name='standalone accumulated precipitation; coupled-driver units unresolved')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fz0', &
          this%fz0(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'm', 'surface roughness length')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'fmc_g', &
          this%fmc_g(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'kg kg-1', 'ground fuel moisture content')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'uf', &
          this%uf(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'm s-1', 'eastward wind used by fire spread')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'vf', &
          this%vf(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'm s-1', 'northward wind used by fire spread')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'zsf', &
          this%zsf(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'm', 'fire-grid terrain height')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'lfn', &
          this%lfn(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, 'm', 'signed level-set distance to fire perimeter')

      call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'nfuel_cat', &
          this%nfuel_cat(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, '1', 'fuel category identifier')

      if (this%output_level > 0) then
          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'ros', &
              this%ros(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'fire_area_change_rate', this%fire_area_change_rate(this%ifps:this%ifpe, this%jfps:this%jfpe))

      end if

      if (this%lfn_diag%enabled) then
          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'active_front_mask', this%lfn_diag%active_front_mask(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'barrier_contact_front_mask', this%lfn_diag%barrier_contact_front_mask(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'band_mask', this%lfn_diag%band_mask(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'ros_lfn_error_front', this%lfn_diag%ros_lfn_error_front(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'grad_norm_ls', &
              this%lfn_diag%grad_norm_ls(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, '1', &
              'level-set gradient norm used during propagation')

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, 'grad_norm_reinit', &
              this%lfn_diag%grad_norm_reinit(this%ifps:this%ifpe, this%jfps:this%jfpe), NF90_FILL_FLOAT, '1', &
              'level-set gradient norm used during reinitialization')

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'lfn_pre_reinit_dbg', this%lfn_diag%lfn_pre_reinit(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'lfn_post_reinit_dbg', this%lfn_diag%lfn_post_reinit(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'rs_interface_mask', this%lfn_diag%rs_interface_mask(this%ifps:this%ifpe, this%jfps:this%jfpe))

          call Add_netcdf_var_mpi (file_output, this%cfbm_comm, this%nx, this%ny, this%ifps, this%ifpe, this%jfps, this%jfpe, &
              'rs_distance_dbg', this%lfn_diag%rs_distance(this%ifps:this%ifpe, this%jfps:this%jfpe))
      end if

      if (DEBUG_LOCAL) call Print_message ('Leaving Save_state...')

    end subroutine Save_state

    subroutine Set_mpi_comm_cfbm (this, mpi_comm_cfbm)

      implicit none

      class (state_fire_t), intent (in out) :: this
      integer, intent (in) :: mpi_comm_cfbm


      this%cfbm_comm = mpi_comm_cfbm
      this%is_cfbm_comm_set = .true.

    end subroutine Set_mpi_comm_cfbm

    !#---------------
    ! Atmospheric-only initialization reads time and atm without ignition data.
    ! Use the same alignment and disabled-interval rules as the fire state.
    subroutine Init_event_clock (clock, config_flags, require_atm_interval)

      implicit none

      type (fire_clock_t), intent (out) :: clock
      type (namelist_t), intent (in) :: config_flags
      logical, intent (in) :: require_atm_interval

      if (require_atm_interval .and. config_flags%interval_atm <= 0) &
          call Stop_simulation ('interval_atm must be positive for atmospheric updates')
      if (config_flags%interval_atm /= -1 .and. config_flags%interval_atm <= 0) &
          call Stop_simulation ('interval_atm must be positive or -1')
      if (config_flags%interval_output /= -1 .and. config_flags%interval_output <= 0) &
          call Stop_simulation ('interval_output must be positive or -1')
      if (config_flags%restart_interval /= -1 .and. config_flags%restart_interval <= 0) &
          call Stop_simulation ('restart_interval must be positive or -1')
      call clock%Init (config_flags%dt, &
          [config_flags%interval_output, config_flags%interval_atm, config_flags%restart_interval])

    end subroutine Init_event_clock

    subroutine Initialize_timekeeping (this, config_flags)

      implicit none

      class (state_fire_t), intent (in out) :: this
      type (namelist_t), intent (in) :: config_flags

      this%dt = config_flags%dt
      call Init_event_clock (this%clock, config_flags, require_atm_interval = .false.)
      this%datetime_start = datetime_t (config_flags%start_year, config_flags%start_month, config_flags%start_day, &
          config_flags%start_hour, config_flags%start_minute, config_flags%start_second)
      this%datetime_end = datetime_t (config_flags%end_year, config_flags%end_month, config_flags%end_day, &
          config_flags%end_hour, config_flags%end_minute, config_flags%end_second)
      if (this%clock%steps == 0) call Stop_simulation ('Fire clock requires a positive event interval')
      this%output_step_interval = -1
      if (config_flags%interval_output > 0) &
          this%output_step_interval = this%clock%Get_step_at_time (int (config_flags%interval_output, INT64), 'interval_output')
      this%atm_step_interval = -1
      if (config_flags%interval_atm > 0) &
          this%atm_step_interval = this%clock%Get_step_at_time (int (config_flags%interval_atm, INT64), 'interval_atm')
      call this%Update_current_datetime ()
      call this%Set_event_schedule ()
      ! Initial forcing and the first coupled flux window start at the origin.
      this%next_atm_step = 0_INT64
      this%datetime_next_atm_update = this%datetime_start

    end subroutine Initialize_timekeeping

    !#---------------
    ! Recover calendar time from the absolute step to avoid cumulative rounding.
    subroutine Update_current_datetime (this)

      implicit none

      class (state_fire_t), intent (in out) :: this

      this%datetime_now = this%clock%Get_datetime_at_step (this%datetime_start, int (this%itimestep, INT64))

    end subroutine Update_current_datetime

    subroutine Set_event_schedule (this)

      implicit none

      class (state_fire_t), intent (in out) :: this

      ! After restart, datetime_start is the original run origin and itimestep
      ! counts all fire steps since that origin. Resuming at 9 s (step 30 for
      ! dt=0.3) with 12 s output schedules the next output at 12 s (step 40).
      ! Each event retains its own interval, measured from the same origin.
      this%final_step = this%clock%Get_step_at_time (this%datetime_end%Count_seconds_since (this%datetime_start), 'Final time')
      if (this%final_step <= this%itimestep) call Stop_simulation ('Final time must follow the current fire state')
      this%next_output_step = Calc_next_event_step (this%itimestep, this%output_step_interval)
      this%next_atm_step = Calc_next_event_step (this%itimestep, this%atm_step_interval)
      if (this%output_step_interval > 0) &
          this%datetime_next_output = this%clock%Get_datetime_at_step (this%datetime_start, this%next_output_step)
      if (this%atm_step_interval > 0) &
          this%datetime_next_atm_update = this%clock%Get_datetime_at_step (this%datetime_start, this%next_atm_step)

    end subroutine Set_event_schedule

    function Check_and_advance_atm_event (this) result (return_value)

      implicit none

      class (state_fire_t), intent (in out) :: this

      logical :: return_value

      return_value = Check_and_advance_event (this%itimestep, this%next_atm_step, this%atm_step_interval)
      if (return_value) this%datetime_next_atm_update = this%clock%Get_datetime_at_step (this%datetime_start, this%next_atm_step)

    end function Check_and_advance_atm_event

    subroutine Set_vars_to_default (this, config_flags)

      implicit none

      class (state_fire_t), intent (in out) :: this
      type (namelist_t), intent (in) :: config_flags


      if (config_flags%ideal_opt == 1) then
        this%uf(this%ifps:this%ifpe, this%jfps:this%jfpe) = config_flags%zonal_wind
        this%vf(this%ifps:this%ifpe, this%jfps:this%jfpe) = config_flags%meridional_wind
      else
        this%uf = 0.0
        this%vf = 0.0
      end if
      this%fmc_g = config_flags%fuelmc_g
        ! Init lfn more than the largest domain side
      this%lfn(this%ifps:this%ifpe, this%jfps:this%jfpe) = 2.0 * &
          max ((this%ifde - this%ifds + 1) * this%dx, (this%jfde - this%jfds + 1) * this%dy)
        ! Init tign_g a bit into the future
      this%tign_g(this%ifps:this%ifpe, this%jfps:this%jfpe) = epsilon (this%tign_g)

      this%fuel_frac(this%ifps:this%ifpe, this%jfps:this%jfpe) = 1.0
      this%fire_area(this%ifps:this%ifpe, this%jfps:this%jfpe) = 0.0
      this%fuel_frac_burnt_dt(this%ifps:this%ifpe, this%jfps:this%jfpe) = 0.0
      this%fgrnhfx(this%ifps:this%ifpe, this%jfps:this%jfpe) = 0.0
      this%fgrnqfx(this%ifps:this%ifpe, this%jfps:this%jfpe) = 0.0
       if (this%lfn_diag%enabled) then
          this%lfn_diag%grad_norm_ls(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
          this%lfn_diag%grad_norm_reinit(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
        end if
      ! Fill values mark unavailable atmospheric output; they are not valid FMC inputs.
      ! Atmospheric forcing must replace them before the moisture model advances.
      this%fire_t2(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
      this%fire_q2(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
      this%fire_psfc(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
      this%fire_rain(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
      this%fz0(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
      if (this%init_mode == INIT_MODE_IDEAL) then
        this%fire_t2_old(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
        this%fire_q2_old(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
        this%fire_psfc_old(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
        this%fire_rain_old(this%ifps:this%ifpe, this%jfps:this%jfpe) = NF90_FILL_FLOAT
      end if

      this%emis_smoke = 0.0

      this%unit_fxlat = 2.0 * PI / (360.0 * RERADIUS)  ! earth circumference in m / 360 degrees
      this%unit_fxlong = cos (this%cen_lat * 2.0 * PI / 360.0) * this%unit_fxlat  ! latitude

    end subroutine Set_vars_to_default

  end module state_mod
