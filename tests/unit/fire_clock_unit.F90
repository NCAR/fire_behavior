program fire_clock_unit

  ! Follow seven days of fractional steps across leap day. A drifted clock
  ! changes the event count or date, and a misplaced coupling reset changes
  ! the mean of a constant 7 W m-2 flux. Also test the first resumed window.
  use, intrinsic :: iso_fortran_env, only : INT64, REAL64
#ifdef DM_PARALLEL
  use mpi, only : MPI_Init, MPI_Finalize
#endif

  use fire_clock_mod, only : fire_clock_t, Check_and_advance_event, Calc_next_event_step
  use datetime_mod, only : datetime_t
  use state_mod, only : state_fire_t
  use namelist_mod, only : namelist_t

  implicit none

  type (fire_clock_t) :: clock
  type (state_fire_t) :: grid
  type (namelist_t) :: config
  type (datetime_t) :: origin, now, expected
  integer(INT64) :: next_output, next_exchange
  integer :: scenario_index, step, output_interval, exchange_interval, stop_step, outputs, resets, ierr
  real :: dt
  real(REAL64) :: flux
  real, parameter :: TIMESTEPS(*) = [0.3, 2.0/9.0, 5.0/18.0, 4.0/15.0, 10.0/27.0, 0.222222, 0.111111]
  character(len=40) :: scenario

#ifdef DM_PARALLEL
  call MPI_Init (ierr)
#endif
  call get_command_argument (1, scenario)
  select case (trim (scenario))
    case ('unaligned')
      ! Neither the 4 s event nor the common 2 s interval lands on a 0.3 s step.
      call clock%Init (0.3, [4, 6])
      error stop 'unaligned clock accepted'
    case ('final')
      ! A whole second beyond day seven would require a partial fire step.
      call clock%Init (0.3, [60, 30])
      step = clock%Get_step_at_time (604801_INT64, 'Final time')
      error stop 'unaligned final time accepted'
    case ('missed')
      ! Step 11 must report the missed step 10 event before advancing again.
      next_output = 10
      if (Check_and_advance_event (11, next_output, 10)) error stop 'missed event accepted'
    case ('valid')
      origin = datetime_t (2020, 2, 28, 23, 59, 0)
      Loop_timesteps: do scenario_index = 1, size (TIMESTEPS)
        dt = TIMESTEPS(scenario_index)
        call clock%Init (dt, [120, 60, 180])
        output_interval = clock%Get_step_at_time (120_INT64, 'output')
        exchange_interval = clock%Get_step_at_time (60_INT64, 'exchange')
        stop_step = clock%Get_step_at_time (604800_INT64, 'Final time')
        next_output = output_interval
        next_exchange = 0
        outputs = 0
        resets = 0
        flux = 0.0
        Loop_steps: do step = 0, stop_step
          ! NUOPC resets before an advance, after exporting the previous mean.
          if (Check_and_advance_event (step, next_exchange, exchange_interval)) then
            if (step > 0 .and. abs (flux - 7.0) > 3.0e-5) error stop 'incorrect exchange mean'
            resets = resets + 1
            flux = 0.0
          end if
          if (Check_and_advance_event (step, next_output, output_interval)) then
            outputs = outputs + 1
            now = clock%Get_datetime_at_step (origin, int (step, INT64))
            expected = origin
            call expected%Add_seconds (int (outputs, INT64) * 120)
            if (now /= expected) error stop 'event timestamp drifted'
          end if
          ! Restore schedule phase between output and exchange events.
          if (step == exchange_interval + 1) then
            next_output = Calc_next_event_step (step, output_interval)
            next_exchange = Calc_next_event_step (step, exchange_interval)
          end if
          flux = flux + 7.0_REAL64 * (1.0 / real (exchange_interval))
        end do Loop_steps
        if (outputs /= 5040 .or. resets /= 10081) error stop 'wrong event count'
        now = clock%Get_datetime_at_step (origin, int (stop_step, INT64))
        if (now%datetime /= '2020-03-06_23:59:00') error stop 'calendar rollover failed'
        if (clock%Get_elapsed_seconds (stop_step) /= 604800.0_REAL64) error stop 'long elapsed time drifted'
        if (abs (clock%Get_elapsed_seconds (stop_step) - clock%Get_elapsed_seconds (stop_step-1) - &
            real (clock%seconds, REAL64) / clock%steps) > 1.0e-9_REAL64) error stop 'clock lost subsecond resolution'
      end do Loop_timesteps
      ! The 300 s cadence reported for dt=0.7 is not aligned; 7 s is aligned.
      call clock%Init (0.7, [7, 14, 21])
      if (clock%Get_step_at_time (21_INT64, 'output') /= 30) error stop '0.7 s clock failed'
      ! A 9 s checkpoint precedes the first 12 s output and 18 s exchange.
      ! Restarting must preserve both event phases relative to the cold start.
      config%dt = 0.3
      config%interval_output = 12
      config%interval_atm = 18
      config%restart_interval = 9
      config%start_year = 2020
      config%start_month = 1
      config%start_day = 1
      config%start_hour = 0
      config%start_minute = 0
      config%start_second = 0
      config%end_year = 2020
      config%end_month = 1
      config%end_day = 1
      config%end_hour = 0
      config%end_minute = 1
      config%end_second = 12
      call grid%Initialize_timekeeping (config)
      ! At the origin neither the current driver nor the older WRF call
      ! should write or shift the first output. Both signatures must compile.
      call grid%Handle_output ()
      call grid%Handle_output (config)
      if (grid%next_output_step /= 40) error stop 'output advanced at the origin'
      call grid%Handle_restart (config, initialize = .true.)
      if (grid%restart_step_interval /= 30 .or. grid%output_step_interval /= 40) &
          error stop 'output and restart intervals were not independent'
      if (.not. grid%Check_and_advance_atm_event ()) error stop 'first exchange window did not reset'
      grid%itimestep = 30
      call grid%Update_current_datetime ()
      call grid%Set_event_schedule ()
      if (grid%next_output_step /= 40 .or. grid%next_atm_step /= 60 .or. grid%final_step /= 240) &
          error stop 'restart moved schedule origin'
      if (grid%Check_and_advance_atm_event ()) error stop 'partial exchange window reset on restart'
      grid%itimestep = 60
      if (.not. grid%Check_and_advance_atm_event ()) error stop 'resumed exchange window did not reset'
      if (grid%Check_and_advance_atm_event ()) error stop 'exchange reset repeated at the same step'
      print *, 'fire clock checks passed'
    case default
      error stop 'unknown fire clock scenario'
  end select
#ifdef DM_PARALLEL
  call MPI_Finalize (ierr)
#endif
end program fire_clock_unit
