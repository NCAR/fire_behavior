  module fire_clock_mod

    use, intrinsic :: iso_fortran_env, only : INT64, REAL64
    use, intrinsic :: ieee_arithmetic, only : ieee_is_finite

    use datetime_mod, only : datetime_t
    use stderrout_mod, only : Stop_simulation

    implicit none

    private

    public :: fire_clock_t, Check_and_advance_event, Calc_next_event_step

    ! Six-significant-digit timestep inputs may differ by up to 5 ppm. Limit
    ! normalization to 0.01 step of the common interval to reject ambiguous clocks.
    real(REAL64), parameter :: DT_REL_TOL = 5.0e-6_REAL64, STEP_TOL_MAX = 0.01_REAL64

    type :: fire_clock_t
      ! Reduced rational seconds per fire step. Physics retains the input dt.
      ! These integers remove accumulated representation error from event times.
      integer :: seconds = 0, steps = 0
    contains
      procedure :: Init => Init_clock
      procedure :: Get_step_at_time
      procedure :: Get_datetime_at_step
      procedure :: Get_elapsed_seconds
    end type fire_clock_t

  contains

    !#---------------
    ! Reduce enabled event periods to one common interval in whole seconds.
    pure function Calc_gcd (a, b) result (return_value)

      implicit none

      integer, intent (in) :: a, b

      integer :: return_value
      integer :: other, remainder

      return_value = a
      other = b
      do while (other /= 0)
        remainder = mod (return_value, other)
        return_value = other
        other = remainder
      end do

    end function Calc_gcd

    subroutine Init_clock (this, dt, intervals)

      implicit none

      class (fire_clock_t), intent (out) :: this
      real, intent (in) :: dt
      integer, intent (in) :: intervals(:)

      integer :: interval, common, divisor
      real(REAL64) :: ratio, tolerance

      if (.not. ieee_is_finite (dt)) call Stop_simulation ('dt must be finite and positive')
      if (dt <= 0.0) call Stop_simulation ('dt must be finite and positive')
      common = 0
      do interval = 1, size (intervals)
        if (intervals(interval) > 0) common = Calc_gcd (common, intervals(interval))
      end do
      ! Partial configurations can validate dt without enabling any event.
      if (common == 0) return
      ratio = real (common, REAL64) / real (dt, REAL64)
      if (ratio > real (huge (this%steps), REAL64)) call Stop_simulation ('Fire schedule exceeds timestep counter range')
      tolerance = min (STEP_TOL_MAX, DT_REL_TOL * ratio)
      if (anint (ratio) < 1.0_REAL64 .or. abs (ratio - anint (ratio)) > tolerance) &
          call Stop_simulation ('Time intervals must be integer multiples of dt within the alignment tolerance')
      this%steps = nint (ratio)
      divisor = Calc_gcd (common, this%steps)
      this%seconds = common / divisor
      this%steps = this%steps / divisor

    end subroutine Init_clock

    !#---------------
    ! Map whole seconds from the run origin to an exact, representable step.
    function Get_step_at_time (this, seconds, name) result (return_value)

      implicit none

      class (fire_clock_t), intent (in) :: this
      integer(INT64), intent (in) :: seconds
      character (len = *), intent (in) :: name

      integer :: return_value
      integer(INT64) :: count

      if (this%seconds <= 0 .or. this%steps <= 0) call Stop_simulation ('Fire clock requires a positive event interval')
      if (seconds < 0_INT64) call Stop_simulation (trim (name)//' precedes the simulation origin')
      if (seconds > huge (count) / this%steps) call Stop_simulation (trim (name)//' exceeds clock range')
      count = seconds * this%steps
      if (mod (count, int (this%seconds, INT64)) /= 0) &
          call Stop_simulation (trim (name)//' must align with a fire timestep')
      count = count / this%seconds
      if (count > huge (return_value)) call Stop_simulation (trim (name)//' exceeds timestep counter range')
      return_value = int (count)

    end function Get_step_at_time

    pure function Get_elapsed_seconds (this, step) result (return_value)

      implicit none

      class (fire_clock_t), intent (in) :: this
      integer, intent (in) :: step

      real(REAL64) :: return_value

      return_value = real (int (step, INT64) * this%seconds, REAL64) / this%steps

    end function Get_elapsed_seconds

    function Get_datetime_at_step (this, origin, step) result (return_value)

      implicit none

      class (fire_clock_t), intent (in) :: this
      type (datetime_t), intent (in) :: origin
      integer(INT64), intent (in) :: step

      type (datetime_t) :: return_value
      integer(INT64) :: numerator

      if (step < 0 .or. this%steps <= 0 .or. this%seconds <= 0) call Stop_simulation ('Invalid fire clock step')
      if (step > huge (numerator) / this%seconds) call Stop_simulation ('Fire clock exceeds integer range')
      numerator = step * this%seconds
      return_value = origin
      call return_value%Add_seconds (numerator / this%steps)
      ! Only the subsecond remainder is converted to real, independently of run length.
      return_value%fractional_seconds = real (mod (numerator, int (this%steps, INT64)), REAL64) / this%steps

    end function Get_datetime_at_step

    !#---------------
    ! An event at the checkpoint has already been processed. Disabled events
    ! use a sentinel outside the range of the default integer step counter.
    pure function Calc_next_event_step (step, interval) result (return_value)

      implicit none

      integer, intent (in) :: step, interval

      integer(INT64) :: return_value

      return_value = huge (return_value)
      if (interval > 0) return_value = (int (step, INT64) / interval + 1_INT64) * interval

    end function Calc_next_event_step

    function Check_and_advance_event (step, next, interval) result (return_value)

      implicit none

      integer, intent (in) :: step, interval
      integer(INT64), intent (in out) :: next

      logical :: return_value

      return_value = .false.
      if (interval <= 0) return
      ! Each active event must be processed once at its scheduled step.
      if (int (step, INT64) > next) call Stop_simulation ('Missed scheduled fire event')
      return_value = int (step, INT64) == next
      if (return_value) next = next + interval

    end function Check_and_advance_event

  end module fire_clock_mod
