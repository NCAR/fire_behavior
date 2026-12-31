Output schema
=============

The standalone writer creates one two-dimensional, single-precision variable
for each row below.  All variables use the NetCDF default ``float`` fill value
(``9.96921e36``).  The regression comparator requires the listed dimensions,
units, long name, fill value, and applicability.  Static fields are compared
bit for bit.  Dynamic fields use the configured numerical tolerance after
masks are confirmed equal.

``fire_t2``, ``fire_q2``, ``fire_psfc``, ``fire_rain``, and ``fz0`` are not
applicable to standalone ideal simulations and contain only fill values in
that mode.  WRF input metadata are not required because the standalone reader
identifies its inputs by the established WRF variable names and dimensions.

.. list-table:: Standard CFBM history variables
   :header-rows: 1
   :widths: 18 11 11 37 13

   * - Variable
     - Units
     - Applicability
     - Long name
     - Comparator
   * - ``lats``
     - degrees_north
     - all
     - fire-grid cell-center latitude
     - static
   * - ``lons``
     - degrees_east
     - all
     - fire-grid cell-center longitude
     - static
   * - ``fgrnhfx``
     - W m-2
     - all
     - ground fire sensible heat flux
     - dynamic
   * - ``fgrnqfx``
     - W m-2
     - all
     - ground fire latent heat flux
     - dynamic
   * - ``fire_area``
     - 1
     - all
     - fire-area fraction within cell
     - dynamic
   * - ``fire_area_change_rate``
     - s-1
     - all
     - signed rate of change of fire-area fraction over the fire timestep
     - dynamic
   * - ``fuel_frac_burnt_dt``
     - 1
     - all
     - fuel fraction burned during current fire timestep
     - dynamic
   * - ``fuel_frac``
     - 1
     - all
     - remaining fuel fraction
     - dynamic
   * - ``emis_smoke``
     - kg m-2
     - all
     - fire particulate emissions per cell area during current timestep
     - dynamic
   * - ``fire_t2``
     - K
     - atmospheric
     - air temperature at 2 m
     - dynamic
   * - ``fire_q2``
     - kg kg-1
     - atmospheric
     - water-vapor mixing ratio at 2 m (legacy variable name)
     - dynamic
   * - ``fire_psfc``
     - Pa
     - atmospheric
     - surface air pressure
     - dynamic
   * - ``fire_rain``
     - unresolved [1]_
     - atmospheric
     - standalone accumulated precipitation; coupled-driver units unresolved
     - dynamic
   * - ``fz0``
     - m
     - atmospheric
     - surface roughness length
     - static [2]_
   * - ``fmc_g``
     - kg kg-1
     - all
     - ground fuel moisture content
     - dynamic
   * - ``uf``
     - m s-1
     - all
     - eastward wind used by fire spread
     - dynamic
   * - ``vf``
     - m s-1
     - all
     - northward wind used by fire spread
     - dynamic
   * - ``zsf``
     - m
     - all
     - fire-grid terrain height
     - static
   * - ``lfn``
     - m
     - all
     - signed level-set distance to fire perimeter
     - dynamic
   * - ``nfuel_cat``
     - 1
     - all
     - fuel category identifier
     - static

.. [1] The standalone WRF reader sums ``RAINC`` and ``RAINNC``, which WRF
   stores as accumulated millimetres.  NUOPC rainfall units and accumulation
   semantics are not yet unified, so this attribute describes standalone
   output only and is not a shared-driver contract.
.. [2] ``fz0`` is static in the current regression cases.  The standalone
   reader nevertheless reloads and interpolates ``ZNT`` at every atmospheric
   update and does not assume temporal constancy.

This limited metadata contract does not declare CF compliance and does not
assign a CF ``standard_name`` to ``fire_q2``.

Optional level-set fields
-------------------------

Positive ``output_level`` adds the instantaneous rate of spread ``ros``.
Independently, ``lfn_diag=1`` adds ``grad_norm_ls``, ``grad_norm_reinit``,
``lfn_pre_reinit_dbg``, ``lfn_post_reinit_dbg``, ``rs_interface_mask`` and
``rs_distance_dbg``. See :ref:`level-set history settings <level-set-history>`
for the sampling stage of each field.

Standalone output timing
------------------------

The standalone driver writes history with the atmospheric forcing used for
the completed fire step. It then refreshes any forcing due at that time
before writing a scheduled restart. The history and restart files can
therefore contain different atmospheric fields at the same timestamp.
