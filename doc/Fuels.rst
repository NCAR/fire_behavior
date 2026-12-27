Fuel models and category mapping
================================

``fuel_opt = 1`` selects Anderson 13 compatibility behavior. ``fuel_opt = 2``
selects native Scott and Burgan 40 (SB40), including dead/live Rothermel
calculations and dynamic herbaceous curing. Both choices use the same external
category convention for ideal input, geogrid input, WRF coupling, and restart.

Compiled fuel parameters
------------------------

``physics/fuel_anderson_mod.F90`` and ``physics/fuel_scott_burgan_mod.F90``
define the Anderson and SB40 parameter arrays. Initialization populates each
fuel object from these compiled values. Moisture-response constants remain in
``physics/fmc_wrffire_mod.F90``. Changing these parameters requires rebuilding
the model executable.

External categories and internal indices
----------------------------------------

``nfuel_cat`` retains the external map category. It is written unchanged to
history and restart files. ``fuel_index`` is an integer array of validated rows
in the selected fuel table; physics routines use this array for table access.
This separation prevents an external value such as 204 from becoming an array
subscript in a 41-row table, while preserving interpretable classifications.

Native SB40 resolves categories as follows:

.. list-table:: External codes and internal rows
   :header-rows: 1

   * - External category
     - Fuel group
     - Internal row
   * - 101 through 109
     - GR1 through GR9
     - 1 through 9
   * - 121 through 124
     - GS1 through GS4
     - 10 through 13
   * - 141 through 149
     - SH1 through SH9
     - 14 through 22
   * - 161 through 165
     - TU1 through TU5
     - 23 through 27
   * - 181 through 189
     - TL1 through TL9
     - 28 through 36
   * - 201 through 204
     - SB1 through SB4
     - 37 through 40
   * - 14, 91, 92, 93, 98, 99
     - Explicit nonburnable categories
     - 41

``N_FUEL_CAT_SCOTT_BURGAN`` counts the 40 burnable fuel models. Arrays allocate
``N_FUEL_CAT_SCOTT_BURGAN + 1`` rows, including the shared nonburnable row. This
row count is independent of the number of fuel components or moisture classes.
With ``fuel_opt = 1``, Anderson uses 13 burnable rows and no-fuel row 14.
A Scott and Burgan input map selects the legacy Anderson crosswalk. For
example, code 101 uses Anderson row 1 and code 204 uses row 13. Codes 14,
91, 92, 93, 98 and 99 all select row 14. Both 10 m wind components use the
factor for the resolved row, including the existing 1.e-7 for no fuel.

Earlier Anderson runs could replace Scott and Burgan codes with Anderson
rows in ``nfuel_cat``. History and restart now retain the external codes.
Postprocessing that expects values 1 through 14 should apply the crosswalk
when interpreting those maps. An old file containing only rows cannot
recover the original distinction between urban (91) and barren (99).

Resolution runs over all owned tiles before physics initialization and after
restart category reads. OpenMP distributes the tiles; the initial thread then
reduces invalid-category counts across MPI tasks and reports sample locations.
Unknown, missing, nonfinite, and fractional categories stop the simulation.
Unavailable halo indices remain unresolved; fuel-table consumers use owned
tiles. A new consumer requiring halo indices must establish their categories
and resolve them before table access.

Nonburnable classes
-------------------

The named categories are NB1 (91, urban/developed), NB2 (92, snow/ice), NB3
(93, nonburnable agriculture), NB8 (98, open water), and NB9 (99, barren).
Code 14 is retained as the existing CFBM/WRF no-fuel alias. Their external
identities remain distinct even though the surface-fire solver maps all of
them to one no-fuel row. For example, water is saved as ``nfuel_cat = 98``
while its internal SB40 index is 41.

Native SB40 no-fuel cells have zero consumable load, reaction intensity, and
spread. Their WAF table entry is allocated and initialized so either wind
coupling path can safely access it. The shared row does not change land-surface
properties in the atmospheric model. NB1 does not model structural combustion;
NB3 applies to agricultural land maintained in a nonburnable condition.

Codes 94 through 97 are not implicitly accepted. Neither missing-data values
such as -9999 nor arbitrary custom categories are converted silently to no
fuel. Legacy WRF-Fire internal SB rows 15 through 54 are also rejected in
native mode. Additional classifications require an explicit documented mapping.

Component fuel and moisture treatment
-------------------------------------

Each fuel family maps an external code to one table row with
``Resolve_fuel_index``. The shared ``Resolve_fuel_indices`` method traverses
owned tiles and checks for invalid codes across ranks before table lookup.
``Calc_effective_dead_load`` returns Anderson's oven-dry ``fgi`` or the SB40
dead load including cured herbaceous material. ``Moisture_loads`` maps loads
to moisture classes. ``Calc_prescribed_moisture`` returns the prescribed
Anderson dead value or the SB40 dry-mass mean at the prescribed moisture.

SB40 herbaceous/woody loads and SAV arrays reside in ``fuel_scott_burgan_t``.
They are populated and used by the component calculation. Anderson keeps its
existing ``fgi_live`` representation. A zero-filled live-extinction table is
unnecessary because SB40 live extinction is calculated from the fuelbed state.

SB40 tables store oven-dry dead 1-hour, 10-hour, and 100-hour loads, live
herbaceous load, and live woody load in US short tons per acre. The conversion
to kg m-2 uses ``2000 * 0.45359237 / (43560 * 0.3048**2)``. Herbaceous and woody
SAV values remain distinct from dead 1-hour SAV. Characteristic fuelbed SAV and
dead/live moisture weighting are computed from component surface areas.

At herbaceous moisture of 0.30 or less, all herbaceous load transfers to dead;
at 1.20 or greater, none transfers. Between those limits the transfer is linear.
The cured fraction keeps herbaceous SAV and uses dead 1-hour moisture. Remaining
herbaceous and woody loads enter the live reaction calculation. Live moisture
of extinction is derived from current dead/live fine-fuel loads and dead
moisture; it is not a fixed table of zero values. The calculation includes
Albini's SAV-band weighting of net reaction load and separate dead/live damping.

``fuelmc_g_live`` retains the public Anderson name and default of 0.30. It
initializes herbaceous moisture in SB40. ``fuelmc_g_woody`` initializes SB40
woody moisture and defaults to 0.90.

The defaults are defined in ``namelist_t``. After the namelist is read and
broadcast, the fire driver passes all three configured surface-moisture values
to ``Init_ros_wrffire``. That routine assigns them to the ROS object before any
spread parameters are calculated. All three arguments are required; the ROS
class has no separate defaults. The class vector supplies prescribed SB40 ROS.
Anderson ROS uses cell-level ``fmc_g``. The namelist live-moisture control still
initializes Anderson's live FMC class when the moisture model is active.
The component unit test uses distinct nondefault
values to verify prescribed-moisture propagation and subsequent replacement by
evolving class state. Specify these moistures deliberately for the case:

.. code-block:: fortran

   &fire
     devel_opt = 1,
     fuel_opt = 2,
     fuelmc_g = 0.08,
     fuelmc_g_live = 0.75,
     fuelmc_g_woody = 0.90,
   /

With ``fmoist_run = .false.``, the namelist supplies component moisture.
With evolving moisture, ``fmc_gc(i, class, j)`` stores water mass per unit
oven-dry fuel mass [kg kg-1] in memory and in the restart. The table maps
the SB40 moisture axis to the six reaction components in ``Component_loads``.

.. list-table:: SB40 moisture and reaction components
   :header-rows: 1

   * - Class
     - Moisture
     - Prescribed control
     - Reaction components using this moisture
   * - 1
     - Dead 1 h
     - ``fuelmc_g``
     - 1 (dead 1 h) and 4 (cured herbaceous)
   * - 2
     - Dead 10 h
     - ``fuelmc_g``
     - 2 (dead 10 h)
   * - 3
     - Dead 100 h
     - ``fuelmc_g``
     - 3 (dead 100 h)
   * - 4
     - Dead 1000 h
     - ``fuelmc_g``
     - None. The class evolves with zero load.
   * - 5
     - Live herbaceous
     - ``fuelmc_g_live``
     - 5 (remaining live herbaceous). Also sets the transfer to 4.
   * - 6
     - Live woody
     - ``fuelmc_g_woody``
     - 6 (live woody)

The four evolving dead classes start at equilibrium with the forcing.
The two live classes start at the corresponding namelist values.
Anderson retains five classes. Both live classes retain the existing very long
relaxation time of 1e9 hours; separate state variables do not constitute a
physiological vegetation-moisture model. Curing uses current herbaceous state
whenever ROS parameters are updated.

For SB40, ``fmc_g`` is a dry-load-weighted mean used by consumption diagnostics
and coupling. ROS uses the individual classes, including their separate live
values, before this aggregation. It never substitutes that mean for component
moisture.

Consumption and coupled heat
----------------------------

``fuel_load_g`` holds total consumable dry mass, including live components.
Curing redistributes this inventory. All components share the same exponential
consumption fraction. For a dry mass consumption rate ``R`` [kg m-2 s-1],
sensible heat flux is ``R H`` and latent heat flux is
``R (fmc_g + 0.56) XLV`` [W m-2]. Anderson uses 17.433 MJ kg-1 for ``H``.
SB40 uses 8000 BTU lb-1 except for GR6, which uses 9000 BTU lb-1.
Both families use the dry mass directly for combustion. Moisture still
affects spread through ignition energy and damping.

Consequently, ``Init_fuel_vars`` uses total ``fgi`` for the consumable inventory.
Using ``Calc_effective_dead_load`` there would discard the live inventory and
make available mass depend on curing. That function describes a dead
partition; it does not define the total inventory for the component formulation.

Restarts retain external categories and prognostic moisture and consumption
state. Internal indices are reconstructed, then component ROS parameters are
recomputed from restored moisture. Curing must not reinitialize the stored
burn fraction or consumable inventory.

SB40 restart files carry ``sb40_formulation = 1`` to identify total dry
inventory and component moisture treatment. Earlier experimental SB40 files
without this attribute are rejected. For prescribed moisture, the three
namelist moisture values must also match the restart metadata. Evolving
moisture is restored from its six-class state. In both modes, the reader
checks the saved ``fmc_g`` against the dry-load mean on burnable cells,
including the local curing partition. It allows six spacings of the expected
default-real mean for rounding of the six class contributions. An inconsistent
mean stops the run before spread or latent heat can use conflicting states.
The check preserves the saved values and the next scheduled update.
Anderson restart compatibility is unchanged.

Unit validation
---------------

``sb40_components_unit`` checks every native category, all accepted no-fuel
aliases, unchanged external metadata, four-tile coverage, the no-fuel WAF row,
component table values, curing thresholds, conserved dry load, separate live
reaction contributions, extinction, six-class moisture weighting, ROS use
of component state, and dry-mass sensible/latent heat including GR6 and NB.
The same map also checks the Anderson crosswalk and both adjusted wind
components. Separate equal-area mixtures exercise the dead and live
reactions below, at and above extinction. For each life state, the reaction
vanishes if the area-weighted mean reaches extinction or if every component
with positive surface area reaches that threshold. The second check prevents
roundoff in the normalized area fractions from sustaining a small reaction
at equality. It leaves the damping calculation for drier mixtures unchanged.
``sb40_unknown_unit``, ``sb40_reserved_nb_unit``,
``sb40_fractional_unit``, ``sb40_missing_unit``, and ``sb40_nonfinite_unit``
require the corresponding invalid map to produce a category diagnostic before
physics access. Existing Anderson moisture and extinction unit tests retain
their scientific expectations while supplying resolved integer rows.
MPI builds also register ``sb40_components_mpi`` and ``sb40_fractional_mpi``;
the latter places an invalid value only on rank zero and checks collective
rejection. The namelist broadcast test uses distinct herbaceous and woody
values with a communicator whose root differs from the world communicator.

The unit-test source describes each setup, its physical assumptions, and the
failure it is intended to detect. Regression configurations and reference
updates are maintained separately from these unit checks.

Independent numerical reference
-------------------------------

The component unit test includes zero-wind, zero-slope numerical values
generated by compiling and running the USFS ``firelab/behave`` library at
commit ``f3b2943e69abca942e795c5b1b45276f6338abb5`` in a separate reference
experiment. The generator is archived outside this repository. These are
model-to-model comparisons, not observational validation. The unit suite
compares CFBM results with fixed reference values; it neither builds nor runs
Behave and requires no C++ reference executable or installed Behave library.

Columns are external fuel code, herbaceous moisture, spread [ft min-1], dead
reaction intensity, live reaction intensity [BTU ft-2 min-1], and live moisture
of extinction [kg kg-1]. Dead class moistures are 0.06, 0.07, and 0.08; woody
moisture is 0.90. The generator evaluates twelve models spanning all six SB40
groups. The unit test fixes eight cases covering full curing, uncured fuel,
woody reaction, coarse dead fuel, and GR6 heat content, with a relative
tolerance of 2e-6 for the default-real CFBM interface.
Live extinction has no physical role in a bed without live fuel; the fixed
numerical assertions compare spread and the two reaction intensities, rather
than requiring the same diagnostic convention for that undefined quantity.

Behave's dynamic-load transfer uses ``1.333 - 1.11 * moisture`` between 0.30
and 1.20. This rounded expression leaves a cured fraction of 0.001 at 1.20.
CFBM uses ``(1.20 - moisture) / 0.90``, clipped to [0, 1], and therefore reaches
exactly zero at 1.20. The fixed numerical references use 0.30 and 1.21 to avoid
conflating that intentional difference with reaction-calculation errors.
Separate unit assertions verify CFBM's 0.30, 0.75, and 1.20 curing fractions.
The reference generator reconstructs base spread from Behave's reaction
intensity, propagating-flux ratio, and heat sink; it does not validate the
complete wind/slope coupling or spatial fire solver.

Sources
-------

* Scott and Burgan (2005), `Standard fire behavior fuel models, RMRS-GTR-153
  <https://www.fs.usda.gov/rm/pubs_series/rmrs/gtr/rmrs_gtr153.pdf>`_, Table 7
  and the dynamic-fuel and nonburnable-model descriptions.
* Andrews (2018), `The Rothermel surface fire spread model and associated
  developments, RMRS-GTR-371 <https://research.fs.usda.gov/treesearch/55928>`_.
* `USFS Behave source at the reference revision
  <https://github.com/firelab/behave/tree/f3b2943e69abca942e795c5b1b45276f6338abb5>`_.
* `LANDFIRE FBFM40 attribute dictionary
  <https://www.landfire.gov/sites/default/files/DataDictionary/LF2025/LF2025_FBFM40ADD.pdf>`_.
