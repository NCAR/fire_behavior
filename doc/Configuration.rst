.. _Configuration:

==============================================
Configuring the Community Fire Behavior Module
==============================================


.. _domain_config:

Configuring a domain with the WRF Pre-processing System (WPS)
=============================================================

Because the CFBM was originally developed as part of the WRF model, creating a domain must be done using the WRF Pre-processing System (WPS). These instructions can be found in `the WRF Users Guide <https://www2.mmm.ucar.edu/wrf/users/wrf_users_guide/build/html/fire.html#running-wrf-fire-on-real-data>`_. To run the CFBM with the UFS or with WRF data, users need to provide a geo_em.d01.nc file containting the interpolated static data fields.

Future releases will include a method for creating domains without needing to compile WPS.

.. _namelist:

Namelist Configuration
======================

The options specific to the CFBM are controlled by a :term:`namelist` file
``namelist.fire`` for standalone and NUOPC runs. When coupled directly to WRF
v4.8.0, these options are read from ``namelist.cfbm``; WRF's ``namelist.input``
enables the coupling (see :ref:`WRF`). This namelist file consists of three
required sections (``&time``, ``&atm``, and ``&fire``) and an optional ``&ideal``
section. The ``ideal_opt`` option and ``&ideal`` section are available only for
standalone runs, not for WRF-CFBM or NUOPC-coupled runs. The available options
in each section are described below.

Example namelists can be found in the various test subdirectories under the ``tests/legacy/`` directory.


&time
---------------------------------

For WRF-CFBM runs, WRF supplies the start/end fields marked required
below, so they may be omitted from ``namelist.cfbm``. See
:ref:`wrf_configuration_ownership` for the ownership and validation rules for
coupled timing, restart, output, and tiling settings.

``start_year``: *integer* (**Required**)
   Start year of the simulation.

``start_month``: *integer* (**Required**)
   Start month of the simulation.

``start_day``: *integer* (**Required**)
   Start day of the simulation.

``start_hour``: *integer* (**Required**)
   Start hour of the simulation.

``start_minute``: *integer* (**Required**)
   Start minute of the simulation.

``start_second``: *integer* (**Required**)
   Start second of the simulation.

``end_year``: *integer* (**Required**)
   End year of the simulation.

``end_month``: *integer* (**Required**)
   End month of the simulation.

``end_day``: *integer* (**Required**)
   End day of the simulation.

``end_hour``: *integer* (**Required**)
   End hour of the simulation.

``end_minute``: *integer* (**Required**)
   End minute of the simulation.

``end_second``: *integer* (**Required**)
   End second of the simulation.

``dt``: *real* (Default: ``2.0``)
   Model (fire) integration time step in seconds. This controls how often the fire model advances.

``interval_output``: *integer* (**Required**)
   [Units: s]
   Specifies the time interval (in seconds) for writing to the history output files.
   The timestamp describes the completed fire state. In standalone and NUOPC
   runs, the saved atmospheric fields are the forcing used during the completed
   fire interval, before the next atmospheric refresh. For example, with 4 s
   fire and atmospheric intervals, output at 60 s contains the 56 s forcing.
   This output ordering does not change the forcing used for fire integration.

``num_tiles``: *integer* (Default: ``1``)
   Number of OpenMP tiles per MPI process. The fire computations loop over ``num_tiles`` tiles under ``!$OMP PARALLEL DO``, so this sets the shared-memory (OpenMP) threading granularity. The example namelists in ``tests/legacy/`` use ``num_tiles = 16``.


&atm
----
``kde``: *integer* (Default: ``1``)
   Number of vertical levels for the atmospheric simulation

``interval_atm``: *integer* (Default: ``-1``)
   [Units: s]
   Time interval for incoming atmospheric data. In offline runs, set a positive
   value with an exact record at each requested update in ``wrf.nc``. The
   default ``-1`` is an unset value; it does not detect the interval automatically.
   Standalone idealized runs do not read atmospheric data and ignore this option,
   so it may be left at its default. NUOPC runs require a positive atmospheric
   coupling interval. WRF-CFBM coupling uses WRF's time stepping instead
   and does not use this option (see :ref:`WRF`).


Numerical precision
-------------------

Atmospheric coordinates
~~~~~~~~~~~~~~~~~~~~~~~

The WRF-data reader accepts single- or double-precision ``XLAT`` and ``XLONG``
and retains cell-centre coordinates in double precision when constructing the
NUOPC atmospheric grid. Existing single-precision WRF files remain supported;
promoting their stored values cannot recover coordinate precision already lost.

The standalone inverse Lambert transform evaluates its geometry in double
precision before returning grid indices at the existing precision. This avoids
loss of interpolation detail when subtracting large pole and radius terms.
The forward transform and stored fire-grid coordinates retain their existing
precision, so this change does not relocate the fire grid or change its spacing.

Fuel accounting
~~~~~~~~~~~~~~~

Remaining fuel and the fraction consumed during each fire timestep are calculated
and stored internally in double precision. Subcell interpolation, burning-curve
evaluation, and accumulation retain that precision before successive remaining
fractions are subtracted. This preserves small consumption increments when most
of the fuel is still present. The burning law and fractional accounting are
unchanged. Heat and emission calculations use the more precise increments;
output fields retain their existing single-precision NetCDF representation.


&fire
-----

``fire_print_msg``: *integer* (Default: ``0``)
   Debug print level for the fire module.
     Levels greater than 0 will print extra messages at run time.

     0: no extra prints

     1: Extra prints

     2: More extra prints

     3: Even more extra prints

``fire_atm_feedback``: *real* (Default: ``1.0``)
   Multiplier for heat fluxes from the fire to the atmosphere.
     0.0: one-way (atmosphere --> fire) coupling.

     1.0: normal two-way coupling.

     Intermediate values will vary the amount of forcing provided from the fire to the :term:`dynamical core`.

``fire_upwinding``: *integer* (Default: ``9``)
   This option controls the type of upwinding scheme used for calculating the normal spread of the fire front. The choice of upwinding scheme significantly impacts the accuracy of fire spread simulations. Higher-order schemes, like WENO3 and WENO5, generally offer better accuracy but can be more computationally expensive and unstable in heterogeneous fuels and terrain, producing numerical instability.
     0: Central Difference: Uses central differences for calculating gradients, combining left- and right-sided differences for both x- and y-directions to compute a central gradient approximation.

     1: Standard: Employs an upwind scheme, selecting between left- and right-sided differences based on flow direction.

     2: Legacy Godunov: A first-order, component-based (x,y) upwind scheme based on Osher & Fedkiw.

     3: ENO1: The First-Order Essentially Non-Oscillatory (ENO1) scheme uses the smoothest stencil to avoid sharp gradients, which can lead to underestimations of fire area and errors in the rate of spread.

     4: Classical Godunov: The propagation Hamiltonian uses
     the Godunov magnitude while the wind- and slope-relative ROS calculation
     uses signed Godunov normal derivatives. This propagation option requires
     ``fire_upwinding_reinit=5``.

     5: 2nd-order: Calculates gradients using a second-order central difference.

     6: WENO3: Third-Order Weighted Essentially Non-Oscillatory (WENO3) scheme.

     7: WENO5: Fifth-Order Weighted Essentially Non-Oscillatory (WENO5) scheme.

     8: Hybrid WENO3/ENO1: A hybrid scheme that combines WENO3 in a band surrounding the fire front interface with ENO1 for regions further away. This approach reduces computational cost while maintaining accuracy near the front.

     9: Hybrid WENO5/ENO1 (default): Similar to option 8, but uses WENO5 instead of WENO3 in the band surrounding the fire front. This approach reduces computational cost while maintaining accuracy near the front.

     10: Hybrid WENO5/ENO1 with a cosine transition from WENO5 to ENO1
     across the outer half of the LFN-distance band.

``fire_viscosity``: *real* (Default: ``0.4``)
   Artificial viscocity in :term:`level-set method` away from the near-front region.

``fire_lsm_reinit``: *logical* (Default: ``.true.``)
   Flag to activate reinitialization of the :term:`level-set method`

``fire_lsm_reinit_iter``: *integer* (Default: ``1``)
   Number of iterations for reinitialization :term:`PDE`

``fire_upwinding_reinit``: *integer* (Default: ``4``)
   Numerical scheme (space) for reinitialization :term:`PDE`.
     1: WENO3

     2: WENO5

     3: hybrid WENO3-ENO1

     4: hybrid WENO5-ENO1

     5: Sign-aware Godunov gradient with intrinsic Russo-Smereka interface
     pinning. The one-sided derivative branch is selected from the frozen
     pre-reinitialization sign. The entering zero contour, sign, and subcell
     distance are frozen before the pseudo-time iterations. On the detected
     interface ring, the distance estimate is capped at 1.5 times the larger
     horizontal grid spacing. The post-reinitialization no-retreat clamp is
     applied only where the level set was negative at the start of the physical
     timestep, allowing
     reinitialization to increase the level-set value on previously unburned
     cells.

``reinit_rs_buffer_ngp``: *integer* (Default: ``0``)
   Nonnegative number of grid-cell layers added around the detected
   Russo-Smereka interface ring for ``fire_upwinding_reinit=5``. A value of
   0 pins only the ring.

``reinit_pseudot_rate``: *real* (Default: ``-1.0``)
   Reinitialization pseudo-time rate [m s-1]. The sentinel value ``-1.0``
   preserves legacy coefficient mode, in which each PDE iteration uses
   the pseudo-time increment ``reinit_pseudot_coef * dx`` [m]. A nonnegative
   value applies the total pseudo-time increment ``reinit_pseudot_rate * dt``
   [m] per model step, divided equally among ``fire_lsm_reinit_iter``
   iterations.

``reinit_pseudot_cfl``: *real* (Default: ``0.5``)
   Positive upper bound on ``dt_pseudo/min(dx,dy)`` in rate mode. The model
   stops when this bound is exceeded and reports stable alternatives for the
   iteration count, pseudo-time rate, or physical timestep. This check does not
   alter legacy coefficient mode.

``fire_lsm_band_ngp``: *integer* (Default: ``4``)
   Width in grid points of the numerical LFN-distance band. Propagation
   options 8 and 9 use WENO3 or WENO5, respectively, where
   ``abs(lfn) < fire_lsm_band_ngp * dx`` and ENO1 outside. Option 10 uses full
   WENO5 within that threshold, a cosine WENO5-to-ENO1 blend out to twice the
   threshold, and ENO1 beyond it. The condition is recalculated from the
   current LFN at every Runge-Kutta stage. Reinitialization options 3 and 4
   use the same parameter for their established LFN-distance stencil
   selection. This numerical control is independent of ``use_active_front``.

``fast_dist_reinit_at_startup``: *logical* (Default: ``.false.``)
   Sweep the observed perimeter once when it becomes active. A zero-time
   perimeter is swept before initial output. A delayed perimeter is swept
   at its aligned ignition time, before propagation on the following step.
   Restarting before activation preserves the pending sweep. Restarting at
   or after activation uses the saved level set without repeating the sweep.
   This option requires ``fire_is_real_perim = .true.`` to have an effect.
   It uses method 1 independently of ``fast_dist_reinit_opt``. Both startup
   and periodic fast sweeping require equal horizontal grid spacings.

``fast_dist_reinit_opt``: *integer* (Default: ``0``)
   Periodic fast-distance reinitialization method used during time stepping.
   A value of 0 disables periodic fast-distance reinitialization and a value
   of 1 selects the fast-sweeping method. This option does not disable an
   explicitly enabled startup pass.

``fast_dist_reinit_freq``: *integer* (Default: ``600``)
   Number of model timesteps between periodic fast-distance reinitialization
   operations when ``fast_dist_reinit_opt=1``. Use a positive integer.
   The first step and every frequency interval thereafter are eligible.
   While an observed perimeter is pending, skip these passes without
   resetting the schedule.

``fire_lsm_zcoupling``: *logical* (Default: ``.false.``)
   When true, uses ``fire_lsm_zcoupling_ref`` instead of ``fire_wind_height`` as a reference height to calculate the logarithmic surface layer wind profile

``fire_lsm_zcoupling_ref``: *real* (Default: ``50.0``)
   [Units: m]
   Reference height from which the velocity at ``fire_wind_height`` is calculated using a logarithmic profile

``fire_viscosity_bg``: *real* (Default: ``0.4``)
   Artificial viscosity in the near-front region

``fire_viscosity_band``: *real* (Default: ``0.5``)
   Number of times the hybrid advection band to transition from ``fire_viscosity_bg`` to ``fire_viscosity``

``fire_viscosity_ngp``: *integer* (Default: ``2``)
   Number of grid points around lfn=0 where ``fire_viscosity_bg`` is used

``fmoist_run``: *logical* (Default: ``.false.``)
   Enables evolving class moisture on the fire grid. The first moisture call
   initializes the four dead classes from equilibrium with the atmospheric
   forcing. The live class starts at ``fuelmc_g_live``. SB40 uses this value
   for herbaceous fuel and ``fuelmc_g_woody`` for woody fuel. Initialization
   occurs independently of the update cadence and copies that forcing into the
   previous-forcing state. Missing, nonfinite, or invalid forcing stops the run.
   Effective moisture ``fmc_g`` is used by the spread model; class state
   ``fmc_gc`` is stored in checkpoints, not ordinary output.

   The effective initialization time is the first call's ``itimestep*dt``
   timestamp, normally ``dt`` seconds from the original run origin. Initialization
   applies zero elapsed moisture time. Later updates use the interval since
   initialization or the last update. This retains the existing component's
   timestamp convention without introducing an artificial initial advance.

``fmoist_freq``: *integer* (Default: ``0``)
   Frequency of moisture updates after initialization.
     0: use ``fmoist_dt``

     k>0: every "k" timesteps

``fmoist_dt``: *real* (Default: ``600.0``)
   [Units: s]
   Numerical update interval of the moisture model (only used if ``fmoist_freq=0``),
   measured from its effective initialization time. It is distinct from a fuel
   class's physical response time. Step-based updates retain their phase relative
   to the original run origin. For example, with ``dt=4`` and ``fmoist_freq=3``,
   initialization occurs at 4 s, the first update at 12 s uses 8 s elapsed time,
   and subsequent updates use 12 s intervals.

   Checkpoints save initialization status/time, class moisture, previous forcing,
   last/next update times, and the moisture activation and cadence settings.
   A resumed run restores this state without reinitialization and requires the
   same activation and cadence. New checkpoints cannot be written before
   moisture initialization. Older checkpoints without explicit initialization
   status or time are accepted for time-based cadence when their positive next-update
   time establishes initialization and their saved interval matches ``fmoist_dt``.
   Legacy step-based files are rejected because their metadata cannot distinguish
   initialized state from the old delayed-initialization
   defect. Prescribed-moisture legacy files remain readable. This compatibility
   rule does not resolve the separate humidity-convention audit.

``fire_wind_height``: *real* (Default: ``1.0``)
   [Units: m]
   Height of uah,vah wind in fire spread formula

``wind_vinterp_opt``: *integer* (Default: ``0``)
   Selects the wind source and vertical treatment.

   * ``0``: use 3D wind profiles. Horizontal mapping to the fire grid precedes
     vertical sampling at ``fire_wind_height``. When ``fire_lsm_zcoupling`` is
     enabled, sample at its reference height before applying the logarithmic
     adjustment to the fire wind height.
   * ``1``: use 10 m winds and apply fuel-dependent wind adjustment factors
     (WAFs).

``hinterp_opt``: *integer* (Default: ``2``)
   Selects horizontal interpolation of atmospheric fields onto the fire grid
   in standalone and WRF-CFBM runs.

   * ``1``: nearest neighbor.
   * ``2``: bilinear interpolation.

   In WRF-CFBM runs, 3D winds honor this option for both wind components and their
   height profiles. See :ref:`wrf_wind_interpolation` for the interpolation
   sequence, roughness, and terrain reference used in WRF-CFBM runs.

``fire_is_real_perim``: *logical* (Default: ``.false.``)
   Determines if the supplied perimeter represents an observed fire boundary.
   When this option is true, set ``fire_num_ignitions=1`` and use
   ``fire_ignition_start_time1`` for the perimeter activation time.  The line
   coordinates, radius, rate of spread, and end time in ignition record 1 are
   ignored.

     .true. = observed perimeter

     .false. = point/line ignition

``frac_fburnt_to_smoke``: *real* (Default: ``0.02``)
   [Units: kg/kg]
   Fraction of burned fuel mass released as smoke when ``emis_opt=0``. The
   default corresponds to 20 g of smoke per kilogram of burned fuel.

``fuelmc_g``: *real* (Default: ``0.08``)
   Ground dead fuel moisture content (:term:`FMC`), in kg water per kg dry fuel.
   Anderson surface loads are oven-dry masses. The spread calculation uses
   this dry load directly. Moisture still affects preignition heat, damping
   and extinction.

   Anderson releases 17.433 MJ of sensible heat per kilogram of dry fuel.
   Latent heat accounts for the fuel water plus 0.56 kg of water
   from combustion. At a fixed consumption rate and moisture ratio ``M``,
   both fluxes increase by a factor of ``1 + M`` relative to versions that
   divided the dry load by ``1 + M``. Changes in spread can also change
   consumption. Regenerate comparison runs with the same model version
   when assessing reproducibility.

``fuelmc_g_live``: *real* (Default: ``0.30``)
   Live moisture for Anderson and live herbaceous moisture for SB40
   [kg water per kg dry fuel]. SB40 herbaceous fuel is fully cured at 0.30
   and uncured at 1.20. See :doc:`Fuels` for component handling.

``fuelmc_g_woody``: *real* (Default: ``0.90``)
   SB40 live woody initial or prescribed moisture [kg water per kg dry fuel].
   Anderson uses only the single live class.

``fuelmc_c``: *real* (Default: ``1.00``)
   Fuel moisture content of the canopy

``fuel_opt``: *integer* (Default: ``1``)
   Fuel type model.
     1: Anderson 13 compatibility mode.

     2: Native Scott and Burgan 40 with dead/live component ROS.

   Input categories remain external identifiers. See :doc:`Fuels` for
   ``fuel_index``, named nonburnable classes, component tables, and restart rules.

``ros_opt``: *integer* (Default: ``0``)
   Rate of Spread (ROS) parameterization option.
     0: Rothermel model (only option currently implemented)

   For burnable cells, effective ground moisture ``fmc_g`` must be finite and
   nonnegative, and fuel-table extinction moisture ``fuelmce`` must be finite
   and positive. Both use kg water per kg dry fuel. Invalid inputs stop with
   the cell indices or fuel category in the diagnostic. Fuel-table values are
   checked during initialization, and prescribed ``fuelmc_g`` is checked in
   the namelist (zero moisture is allowed). The moisture component validates
   fixed averaging weights during initialization and checks computed classes
   before averaging and updating spread parameters. The restart reader checks
   restored class and effective moisture separately: ``fmc_g`` is read directly,
   not recomputed from ``fmc_gc``, and prescribed-moisture restarts have no class
   state. Spatial moisture checks run outside OpenMP tile regions and exclude
   nonburnable cells.
   Existing restart checks also require available class state and forcing history.

   Aggregate moisture damping retains the existing polynomial below extinction
   and is zero at or above extinction. Reaction intensity, ``iboros`` (reaction
   intensity times residence time), and the Rothermel base spread rate are
   therefore zero at extinction. The stored physical moisture is not capped.
   The independent empirical chaparral spread law for Anderson category 4 is
   unchanged; its reaction-based flame length is zero at or above extinction.

   Restart files retain physical moisture. The reader reconstructs spread
   parameters from that state using the current damping calculation, so no
   new restart field or namelist option is required. Checkpoints from earlier
   versions remain readable when their state and metadata satisfy the restart
   compatibility checks. A legacy checkpoint can contain flame diagnostics
   calculated with the old damping; these are replaced at the next fire advance.
   Readability does not imply
   numerical equivalence across the extinction correction. Continuity must be
   assessed with continuous and restarted runs of the same model revision.

``fmc_opt``: *integer* (Default: ``-1``)
   :term:`FMC` model
     -1 = Constant fuel moisture (only option currently implemented)

``ideal_opt``: *integer* (Default: ``0``)
   Available only for standalone runs. Selects a real-world or an idealized
   standalone simulation; it does not configure idealized WRF-CFBM or
   NUOPC-coupled simulations.
     0: Real-world run. The domain (grid, map projection, fuel, and topography) is read from ``geo_em.d01.nc`` and the fire is driven by external atmospheric data.

     1: Idealized run. The domain and a constant wind forcing are constructed from the ``&ideal`` section below instead of being read from input files. Idealized runs do not support the fuel moisture model (``fmoist_run`` must be ``.false.``).

``fire_num_ignitions``: *integer* (Default: ``0``)
   Number of ignitions for fire initiation. Maximum of 5.

.. note::
  For each additional fire ignition, you must specify an additional set of ignition parameters below, with increasing numerical suffixes ( *e.g.* ``fire_ignition_start_lon2``, ``fire_ignition_start_lon3``, etc. )

``fire_ignition_start_lon1``: *real* (Default: ``0.0``)
   Longitude of first ignition start point.

``fire_ignition_start_lat1``: *real* (Default: ``0.0``)
   Latitude of first ignition start point.

``fire_ignition_end_lon1``: *real* (Default: ``0.0``)
   Longitude of first ignition end point.

``fire_ignition_end_lat1``: *real* (Default: ``0.0``)
   Latitude of first ignition end point.

``fire_ignition_ros1``: *real* (Default: ``0.01``)
   [Units: m/s]
   Rate of spread for first ignition (Rothermel parameterization).

``fire_ignition_start_time1``: *real* (Default: ``0.0``)
   [Units: s]
   Start time of first ignition in seconds (counting from the beginning of the simulation)

``fire_ignition_end_time1``: *real* (Default: ``0.0``)
   [Units: s]
   End time of first ignition in seconds (counting from the beginning of the simulation)

``fire_ignition_radius1``: *real* (Default: ``0.0``)
   [Units: m]
   Radius of the ignition area for first ignition.

``ros_cap_value``: *real* (Default: ``6.0``)
   Developer control in the ``devel`` namelist block, read when
   ``devel_opt > 0``. [Units: m s-1]

   A positive value sets the upper bound applied to the combined no-wind,
   wind, and slope rate of spread calculated by the Rothermel
   parameterization. A value less than or equal to 0 disables the cap. The
   default retains the historical 6 m s-1 upper bound.

``rothermel_wind_speed_cap``: *real* (Default: ``30.0``)
   Developer control in the ``devel`` namelist block, read when
   ``devel_opt > 0``. [Units: m s-1]

   A positive value limits the wind speed used to calculate the Rothermel
   wind enhancement factor. A value less than or equal to 0 disables this
   wind-input cap. The option does not modify the atmospheric wind fields and
   does not apply to the chaparral rate-of-spread formulation. The final
   combined rate of spread remains independently controlled by
   ``ros_cap_value``.

``output_level``: *integer* (Default: ``0``)
   Developer-facing output selector in the ``devel`` namelist block. Values
   greater than 0 add these fields to NetCDF output:

   * ``ros`` is the modeled rate of spread [m s-1] evaluated from the local
     wind, terrain, fuel, and final propagation-stage level-set normal.
   * ``fire_area_change_rate`` is the signed model-timestep change in the
     dimensionless burned-area fraction [s-1]. The initial output is zero
     because no model advance has occurred. Area introduced during the first
     advance by prescribed ignition or real-perimeter initialization is
     included in the rate.

``lfn_diag``: *integer* (Default: ``0``)
   Developer-facing level-set diagnostic selector in the ``devel`` namelist
   block. A value of 0 disables the diagnostic calculations and storage. A
   value of 1 allocates the diagnostic fields and adds them to NetCDF output,
   independently of ``output_level``:

   * ``active_front_mask`` identifies burned, burnable interface cells that
     touch exterior-connected nonnegative-LFN burnable space when
     ``use_active_front=.true.``. Exterior connectivity is four-neighbor and
     interface contact is eight-neighbor. The field is zero when the option is
     false.
   * ``barrier_contact_front_mask`` identifies burned, burnable interface
     cells that touch only trapped nonnegative-LFN burnable pockets when
     ``use_active_front=.true.``. It is zero when that option is false.
   * ``band_mask`` is the diagnostic support band selected by
     ``use_active_front`` and expanded according to
     ``active_front_band_ngp``. In exact mode, the width-0/1 seed contains the
     burned-side active-front cells and their eight-neighbor exterior
     nonnegative-LFN burnable cells. Larger widths add four-neighbor layers on
     both sides, excluding barrier-contact cells from burned-side expansion.
   * ``ros_lfn_error_front`` is the kinematic rate-of-spread residual [m s-1]
     calculated from the final-stage level-set tendency, propagation-stage
     gradient norm, and modeled rate of spread where the gradient norm is
     numerically resolvable. Its support is the exact pre-reinitialization
     active-front mask when reinitialization occurs in exact-mask mode, the
     exact final active-front mask when it does not, or the area-change band
     in local diagnostic mode.
   * ``grad_norm_ls`` is the propagation-stage level-set gradient norm.
   * ``grad_norm_reinit`` is the gradient norm from PDE reinitialization.
   * ``lfn_pre_reinit_dbg`` and ``lfn_post_reinit_dbg`` are the level-set
     fields immediately before and after the optional PDE step. Both
     samples follow any periodic fast sweep and precede prescribed ignition.
   * ``rs_interface_mask`` is a dimensionless 0/1 field identifying the frozen
     Russo-Smereka interface ring and optional buffer cells.
   * ``rs_distance_dbg`` is the frozen Russo-Smereka distance [m]. The detected
     ring uses the capped subcell estimate; optional buffer cells use the
     entering ``abs(lfn)``. The field is zero outside ``rs_interface_mask`` and
     when Russo-Smereka construction is disabled.

``use_active_front``: *logical* (Default: ``.false.``)
   Diagnostic-only selector in the ``devel`` namelist block. It is read when
   ``devel_opt > 0``, requires ``lfn_diag=1``, and never selects a propagation
   or reinitialization stencil. For both fuel families, codes 14, 91, 92,
   93, 98 and 99 identify nonburnable cells. They block exterior connectivity
   and are excluded from both front masks and from band expansion.

   When false, ``band_mask`` is seeded exactly where
   ``abs(fire_area_change_rate) > 0`` and expanded with
   ``max(0, active_front_band_ngp - 1)`` four-neighbor passes. Every seed is
   retained, including seeds in nonburnable cells where subcell area
   changed. This path performs no exterior-connectivity calculation or
   global convergence loop.

   When true, the model diagnoses the exterior-connected active front and
   barrier-contact interface. A timestep with fast-distance or PDE
   reinitialization computes the exact masks before and after reinitialization;
   a timestep without reinitialization computes them once on the final LFN.
   The saved masks follow the final LFN after prescribed ignition. With
   ``fire_print_msg > 1``, the model reports the exact connectivity-call count
   for each physical timestep. The initial output contains zero masks and zero
   ``ros_lfn_error_front`` because no physical timestep has occurred.

``active_front_band_ngp``: *integer* (Default: ``4``)
   Nonnegative diagnostic-band width in grid points in the ``devel`` namelist
   block. Values 0 and 1 retain the selected seed; each larger value adds one
   bounded four-neighbor layer per additional grid point. This option controls
   only ``band_mask`` when ``lfn_diag=1`` and does not affect propagation,
   artificial viscosity, or reinitialization.

Each PDE reinitialization also logs the number of strict nonzero sign reversals
between the entering and final level-set fields. If the Russo-Smereka distance
gradient falls below its defensive denominator threshold, each MPI rank also
reports its local fallback count; those cells use the entering ``abs(lfn)``.

``check_isolated_neg_lfn``: *integer* (Default: ``0``)
   Developer diagnostic evaluated after level-set propagation and
   reinitialization, before prescribed ignition is applied. A qualifying
   component contains 1 through 6 cells with ``lfn < 0``, uses eight-neighbor
   connectivity, and does not touch the local MPI patch boundary.

     0: disable the connected-component search

     1: save one diagnostic snapshot at the step endpoint and stop.
        This state precedes ignition insertion, consumption and flux updates.

     2: report the component size and location and continue the simulation
        with the regular history schedule

   Enabled modes allocate search work arrays, scan the local physical domain,
   and perform MPI reductions every model timestep. Report-only mode therefore
   retains the diagnostic cost even when no component is found.

&ideal
------

This section is available only for standalone runs and is read when
``ideal_opt = 1``. It is not available for WRF-CFBM or NUOPC-coupled runs.
It defines an idealized domain (uniform fuel, a simple slope, and a constant
wind) so the standalone model can run without ``geo_em.d01.nc`` or external
atmospheric data.

``nx``: *integer* (Default: ``100``)
   Number of fire-grid points in the x (west-east) direction.

``ny``: *integer* (Default: ``100``)
   Number of fire-grid points in the y (south-north) direction.

``dx``: *real* (Default: ``100.0``)
   [Units: m]
   Grid spacing in the x direction.

``dy``: *real* (Default: ``100.0``)
   [Units: m]
   Grid spacing in the y direction.

``zonal_wind``: *real* (Default: ``5.0``)
   [Units: m/s]
   Constant zonal (west-east) wind component used to force the fire.

``meridional_wind``: *real* (Default: ``0.0``)
   [Units: m/s]
   Constant meridional (south-north) wind component used to force the fire.

``fuel_cat``: *integer* (Default: ``1``)
   Uniform external fuel category assigned to the whole domain. For native SB40,
   use an external code such as 101 (GR1) or 204 (SB4). See :doc:`Fuels`.

``dz_dx``: *real* (Default: ``0.0``)
   Terrain slope in the x direction (rise over run).

``dz_dy``: *real* (Default: ``0.0``)
   Terrain slope in the y direction (rise over run).

``elevation``: *real* (Default: ``0.0``)
   [Units: m]
   Uniform terrain elevation of the domain.

``cen_lat``: *real* (Default: ``40.3636``)
   [Units: degrees]
   Center latitude of the idealized domain.

``cen_lon``: *real* (Default: ``-4.4035``)
   [Units: degrees]
   Center longitude of the idealized domain.

``stand_lon``: *real* (Default: ``-4.4035``)
   [Units: degrees]
   Standard (reference) longitude of the map projection.

``true_lat_1``: *real* (Default: ``40.363``)
   [Units: degrees]
   First true latitude of the map projection.

``true_lat_2``: *real* (Default: ``40.363``)
   [Units: degrees]
   Second true latitude of the map projection.

Timing and perimeter validation

Output, forcing/exchange, restart writes, and the final time must align with
fire steps. Positive ``interval_output``, ``interval_atm``, and
``restart_interval`` values are whole seconds; ``-1`` disables an optional
schedule. At least one positive interval is needed to establish the fire clock.
Output and restart periods need not divide one another. For example,
``dt=0.3``, output every 12 s, forcing every 18 s, and restart writes every 9 s
are supported. An output interval of 13 s with that timestep is rejected.

The common interval is the greatest common divisor of enabled periods. Its
ratio to ``dt`` must differ from the nearest integer by at most
``min(0.01, 5e-6 * ratio)`` fire steps. The 5 ppm allowance covers timestep
inputs rounded to six significant digits, including ``0.222222`` for 2/9 s;
the 0.01-step bound prevents large intervals from admitting ambiguous alignment.
The resulting reduced rational seconds/steps defines the scheduling clock.
All other event and final times must be exactly reachable on this clock.
No tolerance grows with run duration, and no event fires after a missed step.

For example, consider these two accepted schedules:

.. list-table:: Converting event periods to fire-step counts
   :header-rows: 1
   :widths: 45 25 30

   * - Quantity
     - ``dt=0.3`` s
     - ``dt=0.222222`` s
   * - Output / atmosphere / restart periods
     - 12 / 18 / 9 s
     - 12 / 18 / 8 s
   * - Common interval (greatest common divisor)
     - 3 s
     - 2 s
   * - Common interval divided by input ``dt``
     - Approximately 10 steps
     - Approximately 9.000009 steps
   * - Accepted integer step count
     - 10
     - 9
   * - Scheduling timestep (common interval / step count)
     - 3/10 s
     - 2/9 s
   * - Output / atmosphere / restart step intervals
     - 40 / 60 / 30 steps
     - 54 / 81 / 36 steps

In the ``dt=0.3`` example, 3 s is the largest whole-second interval that divides
12, 18, and 9 s. It is used to construct the clock; it does not request an
event every 3 s. In the rounded-timestep column, the discrepancy of about
0.000009 step is smaller than the allowed ``5e-6 * 9 = 0.000045`` step.
The scheduler therefore represents each step as exactly 2/9 s, while physics
continues to use the configured ``dt=0.222222`` s.

For a rejected example, change the ``dt=0.3`` output period to 13 s while
keeping the 18 s atmospheric and 9 s restart periods. Their common interval
becomes 1 s, and ``1 / 0.3`` is about 3.333333 steps. Its distance from the
nearest integer is about 0.333333 step, far above the allowed 0.0000167 step.
The model rejects this schedule because 13 s falls between fire steps.

Event detection uses integer step counts from the original origin. Calendar
timestamps use integer whole seconds and a subsecond remainder, so elapsed
single-precision multiplication cannot stall output or drift across calendar
boundaries. Physics retains the configured ``dt``; normalization corrects the
schedule within the documented input-rounding allowance. The shared
``grid%clock%Get_elapsed_seconds(itimestep)`` interface returns REAL64 scheduling seconds
from the original origin. The moisture component computes its initialization
and elapsed update time from the configured physics timestep.

With the 0.3 s clock above, output every 12 s means output at steps 40, 80,
120, and so on. The event check compares the current step with those integers;
it does not need a floating-point elapsed time to equal 12 s exactly. At step
41, the timestamp is constructed from ``41 * 3 / 10``: 12 whole seconds plus
a 3/10 s remainder after the original start time. With the rounded 2/9 s
clock, the first 12 s output occurs at step 54 because ``54 * 2 / 9 = 12``.
If the caller reaches step 55 without processing that event, the scheduler
reports a missed event instead of writing late or skipping a forcing record.

``interval_atm`` is the exchange cadence, independently of the atmospheric
solver timestep. File-driven and NUOPC entry points require it. Direct WRF
stepping and unforced ideal runs may leave it unset. Supplied positive intervals
are validated. NUOPC uses the exact rational fire clock for ESMF subcycling,
accumulates ``1/atm_step_interval`` of each instantaneous flux, and resets before
the first advance of the next exchange window. The file-driven component
requires an exact record for each requested update. For example, a file
with records every minute supports updates every five minutes. The reader
uses the records at 0, 5, 10 minutes and so on, without interpolation.
A missing update time stops initialization. A restart uses the saved forcing
until the next update on the original schedule.

Standalone stops at the validated final step without overshooting or taking a
partial step. Its endpoint need not be an output, forcing, or restart event.
NUOPC/ESMX run endpoints must additionally be reachable by the host exchange
clock. Direct WRF retains responsibility for its host integration endpoint.

New checkpoints store the reduced clock ratio and atmospheric interval.
Restart restores the original origin and absolute timestep, then reconstructs
the next events strictly after that step. A checkpoint between events therefore
preserves their original phase. Output/restart intervals may change if they
remain compatible with the saved clock; atmospheric cadence must match in
file-driven runs. Restart writes require whole-second boundaries, consistent
with the existing filenames and namelist date interface. The REAL64 fuel fields
and saved perimeter-activation state are unchanged.

For example, start a run at 00:00:00 with ``dt=0.3``, output every 12 s,
and checkpoints every 9 s. A checkpoint at 00:00:09 stores the original
00:00:00 origin and absolute step 30. To resume, the new namelist's ``start_*``
values select 00:00:09, but reading the checkpoint restores that original
origin and step count. The next advance is step 31. The next output is step
40 at 00:00:12, followed by step 80 at 00:00:24. Restarting does not shift
those outputs to 00:00:21 and 00:00:33. Checkpoints continue on their own
9 s schedule, next at step 60 (00:00:18). Both schedules remain measured
from 00:00:00, although their events do not always coincide.

Idealized checkpoints without ``clock_seconds``, ``clock_steps``, and
``interval_atm`` are accepted when their timestamp agrees with the reconstructed
original clock and their other configuration metadata match. File-driven
checkpoints without ``interval_atm`` are rejected with a specific compatibility
diagnostic. This does not infer unknown forcing or humidity semantics. This
checkpoint interface does not provide NUOPC/WRF-host restart support.

For a supplied perimeter, ``fire_ignition_start_time1`` must be nonnegative
and align with a fire timestep. Roundoff-sized offsets are normalized to that
boundary; the requested and effective times are printed when they differ.
Validation uses four default-real roundoff units in the dimensionless step
count, capped at 0.0001 timestep. Clearly interior times are rejected, not
rounded. Prescribed line/circle times do not have this restriction: their
elapsed-time expansion is distinct from level-set propagation.

A perimeter at zero is installed before initial output. A delayed perimeter
is installed at the inclusive end of its scheduled interval and propagates
from the next interval. The former mid-step path could account for elapsed
burning time without propagating for that partial interval; supporting that
case consistently requires a separately reviewed split advance.
