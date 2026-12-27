# Restart continuity

[Documentation index](../README.md)

Run `regression.py suite --suite restart --build-dir=BUILD --run-root=RESULTS`
inside a PBS allocation on NCAR systems. Repeat `--build-dir` for serial,
OpenMP, MPI, and hybrid builds. `compile.sh` still owns compilation and CTest
owns invocation. No production physics is changed by these tests.

The suite uses the existing small circle and terrain geometries, fuel maps,
forcing endpoints, and propagation methods. Their existing configuration
figures remain applicable. This table specifies the different event schedules;
all times are seconds from the original 2020-01-01 00:00:00 origin.

| Configuration | Moisture | Atmospheric records | Restart splits | Perimeter |
| --- | --- | --- | --- | --- |
| circle/restart_prescribed | Prescribed 0.08 kg kg-1 | Idealized, no input file | 28 | Line/point ignition |
| terrain/restart_time | `fmoist_freq=0`, `fmoist_dt=16` | Every 12 s | 4, 12, 28 | Observed perimeter at 8 s |
| terrain/restart_step | `fmoist_freq=3`, `fmoist_dt=12` | Every 12 s | 4, 12, 28 | Observed perimeter at 8 s |
| terrain/sb40_restart | Six classes, `fmoist_freq=0`, `fmoist_dt=16` | Every 12 s | 28 | Observed perimeter at 8 s |

The four configurations above use `dt=4`, run through 60 s, write regular output every 12 s,
and write checkpoints every 4 s. Time-based moisture updates occur at 4, 20,
36, and 52 s. The split at 4 s precedes perimeter activation; 12 and 28 s
follow it. The 28 s split is between moisture updates
and atmospheric records. Step-based moisture initializes at 4 s and first
advances at 12 s using an 8 s interval, then advances every 12 s. These cases
verify initialization before the first scheduled step-based moisture update
and restoration of that state on restart.
A failure remains a failing CTest; the suite has no expected-failure conversion.

Each case runs one uninterrupted integration and a separate cold first segment,
then resumes only from the preceding segment's checkpoint. Generated input files
are copied unchanged to every segment. In particular, shortening a segment does
not regenerate the forcing or change its temperature/humidity trajectory. Input
and incoming-checkpoint hashes, namelists, original/resolved settings, command,
process status, and model logs are retained. Schedule inventories derive from
the original origin, including output after a split between output events.

| Compared content | Acceptance |
| --- | --- |
| Regular output at every scheduled time | Existing static-field bitwise policy and dynamic `rtol=1e-4`, `atol=0`; unchanged schema/metadata checks |
| Physical checkpoint fields in `restart.STATE_FIELDS`, current forcing, previous forcing and five Anderson or six SB40 moisture classes where applicable | Bitwise equality for the same executable and execution layout |
| Checkpoint dimensions, full variable inventory, and global metadata | Exact equality, including clock origin, step count, perimeter activation, and moisture times |
| Fuel fraction and fuel fraction burned in the current timestep | REAL64 storage and a non-REAL32 signal at the final checkpoint; catches quantization even when stored as float64 |
| Independent checkpoint validity | Required fields, finite/unmasked owned cells, expected clock and activation state, class count for the selected fuel family, initialized moisture at 4 s, expected cadence and last/next times, and moisture in (0,1) for these dry-forcing cases |

The restart writer also saves method work arrays `lfn_0/1/2`, `lfn_s0/1/2/3`
and unused crown fluxes `fcanhfx/fcanqfx`. Their values are not all initialized
for these methods. They remain in the schema comparison but are explicitly
listed as uncompared fields. Physical fields are not excluded to obtain a pass.
`lfn_hist` is checked only for observed perimeters, whose initialization sets
it; `fz0` and atmospheric forcing are checked only for real cases. Idealized
runs do not use those atmospheric fields.
Regular-output tolerances do not weaken the exact checkpoint-state comparison.

The 15 integer-step Anderson cases span `serial`, `omp4`, `mpi1`, `mpi4` and
`hybrid4`. They require 65 model invocations, including 15 continuous controls,
and 315 file comparisons (90 output and 225 checkpoint comparisons).

The [SB40 case](cases.md#native-sb40-fuels) adds two continuous controls and
four segments in `serial` and `hybrid4`. Its 12 history and 30 checkpoint
comparisons span the 28 s split. Checkpoints require `sb40_formulation=1` and
six moisture classes. The first checkpoint also checks the separate live
herbaceous and woody values against the namelist.

`summary.json` reports attempted segments, completed segments and failed
comparisons separately. Each case records field metrics and checkpoint
checks in `restart.json`. Failed cases are excluded from cross-layout comparisons
and remain failures in the summary. Cross-layout comparisons use continuous
outputs and the existing comparison policy.

The new configurations use same-revision comparisons and do not select the
historical `github-pr` reference, which does not contain their keys. The
existing reference cases in `pr` retain their approved baseline checks.
No reference candidate is created or approved by this suite.

The suite runs 30 Anderson restart-loading probes for moisture initialization
across the five layouts. Each Anderson `restart_time` case resumes a checkpoint
copy with legacy restart metadata and requires an exact checkpoint match. The legacy copy
omits five attributes recording the initialization flag and time, whether
moisture evolution is enabled, and the step-based and time-based update cadences.
Four additional probes must reject current checkpoints with an unset
initialization flag, changed cadence, future last-update time, or invalid previous
pressure before writing output. Each step-based case must reject the ambiguous
legacy schema. These probes add 30 model invocations and five checkpoint
comparisons to the continuity counts above. Reports keep
expected rejection diagnostics separate from failed continuity comparisons.
Synthetic legacy files exercise schema compatibility; they do not establish
cross-revision equivalence.

Two SB40 probes, one serial and one hybrid, change only the saved
`fmc_g` in a TU1 cell by 0.01 kg/kg at 28 s. All six classes remain intact.
The model must reject this finite inconsistency before producing history.
An ordinary resume would use that mean for latent heat until the next
moisture update at 36 s.

Restart experiments currently require the standalone driver. NUOPC/ESMX and
WRF-host restart continuity are not established here. Existing coupled PR
tests exercise ordinary integrations only. Cross-layout checkpoint transfers,
legacy-file equivalence across scientific corrections, and coupled restart
continuity require separate validation. Fractional timesteps, original-origin
restart phase, and clock/cadence rejection checks are included through the
three [fractional restart configurations](scheduling.md). Each runs in serial
and hybrid mode. The six fractional cases, 15 integer-step Anderson cases
and two SB40 cases give 23 case-level tests. See the
[count breakdown](../README.md#how-test-counts-are-reported)
for CTest, model-invocation, checkpoint-check, and comparison totals.

## Extend a restart experiment

Add `restart_splits` (an increasing list of whole seconds) and the exact
`namelist.time.restart_interval` to a named configuration in `cases.yaml`.
Splits and the final time must align with checkpoint writes; checkpoint writes
must align with the fire timestep. The segment runner derives `time.restart`
and the start/end dates. Add the configuration and executions explicitly to
the `restart` suite. Preserve original forcing and compare every expected
checkpoint and regular output, including the first resumed event.
