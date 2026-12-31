  module ros_wrffire_mod

    use constants_mod, only : CMBCNST, CONVERT_J_PER_KG_TO_BTU_PER_POUND
    use fuel_mod, only : fuel_t, Prescribed_moisture, MAX_MOISTURE_CLASSES
    use fuel_scott_burgan_mod, only : fuel_scott_burgan_t
    use ros_sb40_mod, only : Calc_sb40_parameters
    use ros_mod, only : ros_t

    implicit none

    private

    public :: ros_wrffire_t

    logical, parameter :: FIRE_GROWS_ONLY = .true.
    integer, parameter :: SLOPE_FACTOR = 1.0

      ! fuelheat: fuel particle low heat content [btu/lb]
    real, parameter :: FUELHEAT = CMBCNST * CONVERT_J_PER_KG_TO_BTU_PER_POUND
    integer, parameter :: FIRE_ADVECTION = 1 ! "0 = fire spread computed from normal wind speed/slope, 1 = fireline particle speed projected on normal" "0"

    type, extends(ros_t) :: ros_wrffire_t
      ! Prescribed dry-basis moisture in FMC class order until state is available.
      real, private :: initial_moisture(MAX_MOISTURE_CLASSES)
      real, dimension(:, :), allocatable :: bbb, ischap, betafl, phiwc, r_0
    contains
      procedure, public :: Calc_ros => Calc_ros_wrffire
      procedure, public :: Init => Init_ros_wrffire
      procedure :: Set_prescribed_params
      procedure :: Set_evolving_params
    end type ros_wrffire_t

  contains

    pure function Calc_ros_wrffire (this, ifms, ifme, jfms, jfme, i, j, nvx, nvy, uf, vf, dzdxf, dzdyf) result (return_value)

      implicit none

      ! m/s = (ft/min) * 0.3048 / 60.0 = (ft/min) * .00508
      ! ft/min = m/s * 2.2369 * 88.0 = m/s *  196.850

      class (ros_wrffire_t), intent (in) :: this
      integer, intent (in) :: ifms, ifme, jfms, jfme, i, j
      real, intent (in) :: nvx, nvy, uf, vf, dzdxf, dzdyf
      real :: return_value

      real :: speed, tanphi ! windspeed and slope in the direction normal to the fireline
      real :: umid, phis, phiw, spdms, umidm, excess, ros_back, cor_wind, cor_slope, ros_base, ros_wind, ros_slope


      if (FIRE_ADVECTION /= 0) then
          ! wind speed is total speed 
        speed = sqrt (uf * uf + vf * vf) + tiny (speed)
          ! slope is total slope
        tanphi = sqrt (dzdxf * dzdxf + dzdyf * dzdyf) + tiny (tanphi)
          ! cos of wind and spread, if >0
        cor_wind =  max (0.0, (uf * nvx + vf * nvy) / speed)
          ! cos of slope and spread, if >0
        cor_slope = max (0.0, (dzdxf * nvx + dzdyf * nvy) / tanphi)
      else
          ! wind speed in spread direction
        speed = uf * nvx + vf * nvy
          ! slope in spread direction
        tanphi = dzdxf * nvx + dzdyf * nvy
        cor_wind = 1.0
        cor_slope = 1.0
      end if

      if (.not. this%ischap(i, j) > 0.0) then
          ! Rothermel
        spdms = max (speed, 0.0)
        if (this%rothermel_wind_speed_cap > 0.0) then
          umidm = min (spdms, this%rothermel_wind_speed_cap)
        else
          umidm = spdms
        end if
        umid = umidm * 196.850 ! m/s to ft/min
        phiw = umid ** this%bbb(i, j) * this%phiwc(i, j)
        phis = 0.0
        if (tanphi > 0.0) phis = 5.275 * (this%betafl(i, j)) ** (-0.3) * tanphi ** 2
        ros_base = this%r_0(i, j) * 0.00508 ! ft/min to m/s
        ros_wind = ros_base * phiw
        ros_slope = ros_base * phis
      else
        spdms = max (speed, 0.0)
        ros_back = 0.03333    ! chaparral backing fire spread rate 0.033 m/s   ! param!
          ! spread rate, m/s
        ros_wind = 1.2974 * spdms ** 1.41
        ros_wind = max (ros_wind, ros_back)
        ros_slope = 0.0
        ros_base = 0.0
      end if

      ros_wind = ros_wind * cor_wind
      ros_slope = ros_slope * cor_slope

      return_value = ros_base + ros_wind + SLOPE_FACTOR * ros_slope
      if (this%ros_cap_value > 0.0) return_value = min (return_value, this%ros_cap_value)
      if (FIRE_GROWS_ONLY) return_value = max (return_value, 0.0)

    end function Calc_ros_wrffire

    subroutine Init_ros_wrffire (this, ifms, ifme, jfms, jfme, fuelmc_g_live, fuelmc_g_woody, fuelmc_g)

      implicit none

      class (ros_wrffire_t), intent (in out) :: this
      integer, intent (in) :: ifms, ifme, jfms, jfme
      real, intent(in) :: fuelmc_g_live, fuelmc_g_woody, fuelmc_g


      this%initial_moisture = Prescribed_moisture (fuelmc_g, fuelmc_g_live, fuelmc_g_woody)

      allocate (this%iboros(ifms:ifme, jfms:jfme))
 
      allocate (this%ischap(ifms:ifme, jfms:jfme))
      allocate (this%betafl(ifms:ifme, jfms:jfme))
      allocate (this%bbb(ifms:ifme, jfms:jfme))
      allocate (this%phiwc(ifms:ifme, jfms:jfme))
      allocate (this%r_0(ifms:ifme, jfms:jfme))

    end subroutine Init_ros_wrffire

    !---------------
    subroutine Set_prescribed_params (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
        fuels, fuel_index, fmc_g)

      implicit none

      class (ros_wrffire_t), intent (in out) :: this
      integer, intent (in) :: ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme
      class (fuel_t), intent (in) :: fuels
      real, dimension (ifms:ifme, jfms:jfme), intent (in) :: fmc_g
      integer, dimension(ifms:ifme, jfms:jfme), intent (in) :: fuel_index

      call Prepare_tile (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
          fuels, fuel_index, fmc_g)

    end subroutine Set_prescribed_params

    !---------------
    subroutine Set_evolving_params (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
        fuels, fuel_index, fmc_g, fmc_gc)

      implicit none

      class (ros_wrffire_t), intent (in out) :: this
      integer, intent (in) :: ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme
      class (fuel_t), intent (in) :: fuels
      real, dimension (ifms:ifme, jfms:jfme), intent (in) :: fmc_g
      integer, dimension(ifms:ifme, jfms:jfme), intent (in) :: fuel_index
      real, intent (in) :: fmc_gc(ifms:, :, jfms:)

      call Prepare_tile (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
          fuels, fuel_index, fmc_g, fmc_gc)

    end subroutine Set_evolving_params

    !---------------
    ! Both public entries select their source explicitly. Only this private
    ! tile kernel can receive an absent class array. Anderson spread always
    ! uses the effective moisture already prepared for the same cells.
    subroutine Prepare_tile (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
        fuels, fuel_index, fmc_g, fmc_gc)

      implicit none

      class (ros_wrffire_t), intent (in out) :: this
      integer, intent (in) :: ifts, ifte, jfts, jfte, ifms, ifme, jfms, jfme
      class (fuel_t), intent (in) :: fuels
      real, dimension (ifms:ifme, jfms:jfme), intent (in) :: fmc_g
      integer, dimension(ifms:ifme, jfms:jfme), intent (in) :: fuel_index
      real, intent (in), optional :: fmc_gc(ifms:, :, jfms:)

      real :: fuelload, fueldepth, rtemp1, rtemp2, qig, epsilon, rhob, wn, betaop, e, c, &
          xifr, etas, etam, a, gammax, gamma, ratio, ir, fuelloadm
      real :: moisture(MAX_MOISTURE_CLASSES)
      integer :: i, j, k

      ! Dispatch once per tile. Native SB40 uses class moisture before aggregation;
      ! initial/fixed-moisture calls use the prescribed dead and live controls.
      select type (fuels)
        type is (fuel_scott_burgan_t)
          moisture = this%initial_moisture
          do j = jfts, jfte
            do i = ifts, ifte
              k = fuel_index(i, j)
              if (present(fmc_gc)) moisture = fmc_gc(i, :, j)
              this%ischap(i, j) = 0.0
              call Calc_sb40_parameters (fuels, k, moisture, this%betafl(i, j), this%bbb(i, j), &
                  this%phiwc(i, j), this%r_0(i, j), this%iboros(i, j))
            end do
          end do
          return
      end select

      Loop_j: do j = jfts, jfte
        Loop_i: do i = ifts, ifte
          k = fuel_index(i, j)
          if(k == fuels%no_fuel_cat) then
            this%ischap(i, j) = 0.0
              ! set to 1.0 to prevent grid%betafl(i,j)**(-0.3) to be Inf in fire_ros
            this%betafl(i, j) = 1.0
            this%bbb(i, j) = 1.0
            this%phiwc(i, j) = 0.0
            this%r_0(i, j) = 0.0
            this%iboros(i, j) = 0.0
          else
            this%ischap(i, j) = fuels%ichap(k)
              ! Settings of fire spread parameters from Rothermel
              ! No need to recalculate if FMC does not change
            ! Anderson loading is already expressed as oven-dry mass [kg m-2].
            fuelloadm = fuels%Calc_effective_dead_load (k, this%initial_moisture(5))
            fuelload = fuelloadm * (0.3048) ** 2 * 2.205 ! to lb/ft^2
            fueldepth = fuels%fueldepthm(k) / 0.3048 ! to ft
              ! packing ratio
            this%betafl(i, j) = fuelload / (fueldepth * fuels%fueldens(k))
              ! optimum packing ratio
            betaop = 3.348 * fuels%savr(k) ** (-0.8189)
              ! heat of preignition, btu/lb
            qig = 250.0 + 1116.0 * fmc_g(i, j)
              ! effective heating number
            epsilon = exp (-138.0 / fuels%savr(k))
              ! ovendry bulk density, lb/ft^3
            rhob = fuelload/fueldepth

              ! const in wind coef
            c = 7.47 * exp (-0.133 * fuels%savr(k) ** 0.55)
            this%bbb(i,j) = 0.02526 * fuels%savr(k) ** 0.54
            e = 0.715 * exp (-3.59e-4 * fuels%savr(k))
            this%phiwc(i,j) = c * (this%betafl(i, j) / betaop) ** (-e)

            rtemp2 = fuels%savr(k) ** 1.5
              ! maximum rxn vel, 1/min
            gammax = rtemp2 / (495.0 + 0.0594 * rtemp2)
              ! coef for optimum rxn vel
            a = 1.0 / (4.774 * fuels%savr(k) ** 0.1 - 7.27)
            ratio = this%betafl(i,j)/betaop
              !optimum rxn vel, 1/min
            gamma = gammax * (ratio ** a) * exp(a * (1.0 - ratio))

             ! net fuel loading, lb/ft^2
            wn = fuelload/(1 + fuels%st(k))
              ! moist damp coef
              ! Zero reaction at extinction without capping physical moisture.
              ! Polynomial cancellation can leave a positive residual at equality.
              ! Retain the existing polynomial and arithmetic below extinction.
            if (fmc_g(i, j) >= fuels%fuelmce(k)) then
              etam = 0.0
            else
              rtemp1 = fmc_g(i, j) / fuels%fuelmce(k)
              etam = 1.0 - 2.59 * rtemp1 + 5.11 * rtemp1 ** 2 - 3.52 * rtemp1 ** 3
            end if
              ! mineral damping coef
            etas = 0.174 * fuels%se(k) ** (-0.19)
              !rxn intensity,btu/ft^2 min
            ir = gamma * wn * FUELHEAT * etam * etas
            ! irm = ir * 1055./( 0.3048**2 * 60.) * 1.e-6     !for mw/m^2
            this%iboros(i, j) = ir * 1055.0 / ( 0.3048 ** 2 * 60.0) * 1.e-3 * (60.0 * 384.0 / fuels%savr(k)) ! I_R x t_r (kJ m^-2)
              ! propagating flux ratio
            xifr = exp((0.792 + 0.681 * fuels%savr(k) ** 0.5) &
                * (this%betafl(i, j) + 0.1)) / (192.0 + 0.2595 * fuels%savr(k))

              ! r_0 is the spread rate for a fire on flat ground with no wind.
              ! default spread rate in ft/min
            this%r_0(i, j) = ir * xifr / (rhob * epsilon * qig)
          end if
        end do Loop_i
      end do Loop_j

    end subroutine Prepare_tile

  end module ros_wrffire_mod
