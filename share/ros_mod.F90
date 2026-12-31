  module ros_mod

    use fuel_mod, only : fuel_t

    implicit none

    private
    
    public :: ros_t, ROS_WRFFIRE

    integer, parameter :: ROS_WRFFIRE = 0

    type, abstract :: ros_t
      real, dimension(:, :), allocatable :: iboros
      real :: ros_cap_value = 6.0
      real :: rothermel_wind_speed_cap = 30.0
    contains
      procedure (Calc_ros), deferred :: Calc_ros
      procedure (Init), deferred :: Init
      ! Cold start and prescribed restarts have no evolving class field.
      ! The separate update entry requires class state at compile time.
      procedure (Set_prescribed_params), deferred :: Set_prescribed_params
      procedure (Set_evolving_params), deferred :: Set_evolving_params
    end type ros_t

    abstract interface
      subroutine Init (this, ifms, ifme, jfms, jfme, fuelmc_g_live, fuelmc_g_woody, fuelmc_g)
        import :: ros_t
        implicit none
        class (ros_t), intent (in out) :: this
        integer, intent (in) :: ifms, ifme, jfms, jfme
        real, intent(in) :: fuelmc_g_live, fuelmc_g_woody, fuelmc_g
      end subroutine Init

      subroutine Set_prescribed_params (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
          fuels, fuel_index, fmc_g)
        import :: ros_t, fuel_t
        implicit none
        class (ros_t), intent (in out) :: this
        integer, intent (in) :: ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte
        class (fuel_t), intent (in) :: fuels
        real, dimension(ifms:ifme, jfms:jfme), intent (in) :: fmc_g
        integer, dimension(ifms:ifme, jfms:jfme), intent (in) :: fuel_index
      end subroutine Set_prescribed_params

      subroutine Set_evolving_params (this, ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte, &
          fuels, fuel_index, fmc_g, fmc_gc)
        import :: ros_t, fuel_t
        implicit none
        class (ros_t), intent (in out) :: this
        integer, intent (in) :: ifms, ifme, jfms, jfme, ifts, ifte, jfts, jfte
        class (fuel_t), intent (in) :: fuels
        real, dimension(ifms:ifme, jfms:jfme), intent (in) :: fmc_g
        integer, dimension(ifms:ifme, jfms:jfme), intent (in) :: fuel_index
        real, intent (in) :: fmc_gc(ifms:, :, jfms:)
      end subroutine Set_evolving_params

      pure function Calc_ros (this, ifms, ifme, jfms, jfme, i, j, nvx, nvy, uf, vf, dzdxf, dzdyf) result (return_value)
        import :: ros_t, fuel_t
        implicit none
        class (ros_t), intent (in) :: this
        real, intent (in) :: nvx, nvy, uf, vf, dzdxf, dzdyf
        integer, intent (in) :: ifms, ifme, jfms, jfme, i, j
        real :: return_value
      end function Calc_ros

    end interface

  end module ros_mod
