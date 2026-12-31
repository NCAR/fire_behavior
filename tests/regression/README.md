# CFBM regression tests

Build with `compile.sh`, then run named suites through CTest. Python generates
inputs, checks the saved fields, and compares runs with the same scientific
settings. Standalone serial, OpenMP, MPI, hybrid MPI/OpenMP, NUOPC, and ESMX
use the same interface.

## Start here

Run these commands from the repository root, in a compute allocation on NCAR
systems. Select Python 3.11 or newer with NumPy, netCDF4, and PyYAML. The
[run guide](doc/running.md) explains the shared NCAR environment and MPI setup.
By default, `compile.sh` uses `build/` and `install/` inside the checkout;
both are ignored by Git. Explicit paths remain available for HPC campaigns.

```bash
TEST="/glade/derecho/scratch/$USER/tmp"

./compile.sh --mpi-off \
    --build-dir="$TEST/build/serial" \
    --prefix="$TEST/install/serial"

python -B tests/regression/regression.py suite --suite quick \
    --build-dir="$TEST/build/serial" \
    --run-root="$TEST/results"
```

Use fresh build/install directories for a new configuration. This example tests
only the serial build. For all four builds, including NUOPC and ESMX, use the
[Derecho PBS template](submit_derecho.pbs). It loads the GNU environment, uses
Strict builds, and checks the approved GitHub baseline. Its run directory is
`$TEST/cfbm_<shortCommitHash>_<YYYYMMDD>`.
See the [execution overview](doc/structure.md#execution-overview) for the
difference between one `compile.sh` call and the complete four-build matrix.

## Documentation

| Task | Guide |
| --- | --- |
| Build, submit a PBS job, select suites or exact names | [Running tests](doc/running.md) |
| Select exact namelist options and named configurations | [YAML configuration](doc/configuration.md) |
| Understand terrain, fuel, ignition, winds, and timing | [Case configurations and figures](doc/cases.md) |
| Follow the build/run flow and connections between files | [Execution overview and file relationships](doc/structure.md) |
| Find every compared field and its acceptance rule | [Variable comparison table](doc/comparison.md) |
| Check continuous versus restarted integrations | [Restart continuity](doc/restart.md) |
| Distinguish CTest invocations, model runs, and checkpoint checks | [How test counts are reported](#how-test-counts-are-reported) |
| Understand improvements and remaining legacy coverage | [New and legacy tests](doc/advantages.md) |
| Find outputs or prepare an unapproved reference | [Results and references](doc/references.md) |
| Add or extend a case, namelist option, or output | [Contributor guide](doc/contributing.md) |
| Prepare a model or regression change for review | [PR checklist](doc/pr-checklist.md) |
| Find postponed investigations and unsupported coverage | [Deferred work](doc/deferred.md) |
| Interpret existing passes, failures, and coverage limits | [Validation history](doc/validation.md) |

## Scope and acceptance

The standard history now includes `fire_area_change_rate` (20 fields).
Existing 19-field references lack this quantity and fail full-schema comparison.
Use the [reference procedure](doc/references.md) to generate a separate
candidate and review the added field before activation.

The three cases are `circle`, `fuels`, and `terrain`. Terrain uses
10 m winds or 3D profiles for Anderson and 10 m winds for native SB40.
By default the `small` scale integrates for 60 s on a 72 × 72 fire grid at 100 m spacing
with a 4 s timestep. Terrain also runs through NUOPC and ESMX with MPI and
hybrid MPI/OpenMP. The PR matrix includes 39 Anderson and four SB40 runs.
A complete reference needs all 43 runs. See the
[YAML configuration guide](doc/configuration.md) for exact namelist options,
configuration names, and the `large` scale.
GNU `Strict` builds select the shared `github-pr` baseline by default.
Use `--reference` to override it or `--no-reference` to disable historical
comparison deliberately. Configuration warns when no reference is selected.

GitHub CI runs both `pr` and `restart` using the same four builds; either suite
failing makes the regression check fail. The restart suite compares uninterrupted
and segmented runs from the same revision and needs no stored baseline. Both
suites' reports and model files are retained in the test-evidence artifact.
The [comparison table](doc/comparison.md) separates bitwise checks from numerical
tolerance. Passing without an approved reference establishes the configured
behavior checks and agreement among selected executions, not historical
regression acceptance.

The standalone and coupled pathways map 3D profiles horizontally before
sampling winds at 6.096 m. Standalone bilinear interpolation uses double
precision for weights and summation. The PR suite keeps `fire_upwinding=9`
and checks the 60 s endpoint for the integer-step Anderson cases. SB40
checks every 12 s through 60 s. The rounded timestep case checks every
scheduled output through 72 s. Longer-run experiments remain
separate diagnostics in the [validation history](doc/validation.md).

The original tests are preserved in [tests/legacy](../legacy/README.md), including
`testx`, whose ESMX_Data feedback configuration is not replaced by the generated
cases. They do not run in CI or in the PBS template. For historical
investigations, use `compile_legacy.sh` with separate build/install directories.
Coverage limits and postponed investigations are recorded in
[deferred work](doc/deferred.md).

See [fractional event schedules](doc/scheduling.md) for continuous and restarted
cases selected by `pr` and `restart`.

## How test counts are reported

The complete four-build selection distinguishes CTest invocations, model
integrations, checkpoint-file checks, and comparisons between files. Selecting
fewer builds or filtering cases changes these totals. Reports retain counts
and errors at each level; an expected-rejection probe is not a failed case
when its diagnostic and absence of output match the specified condition.

### PR checks

The `pr` suite runs 40 integer-step cases and three fractional-step cases,
one fractional case per driver. With a complete approved reference, the suite
performs 43 historical, 29 layout and 16 cross-driver comparisons.
The fractional cases also check exact output times and forcing records.

| Build | Fortran unit checks | Python harness invocation | Model runs | Total CTests |
| --- | ---: | ---: | ---: | ---: |
| Serial | 96 | 1 | 6 | 103 |
| OpenMP | 96 | 1 | 8 | 105 |
| MPI | 99 | 1 | 20 | 120 |
| Hybrid | 99 | 1 | 9 | 109 |
| **Total** | **390** | **4** | **43** | **437** |

The [SB40 terrain case](doc/cases.md#native-sb40-fuels) runs in standalone
serial and hybrid mode and on four MPI ranks with NUOPC and ESMX. It checks
heat release, fuel codes and evolving moisture. Native SB40 unit checks
exercise category mapping, curing, component moisture, spread, heat release,
and collective rejection of invalid maps.

Fortran checks cover timing, namelists, moisture initialization and validity,
extinction, perimeter activation, tiling, interpolation, and numerical precision.
The clock checks include long-duration event counts and exchange-window
accumulation/reset.

### Restart checks

The `restart` suite contains 23 case-level tests, 48 moisture-initialization
unit invocations (12 per build) and four Python harness invocations, for
**75 CTests**. The unit and Python checks also run in `pr`.

The 23 cases make **150 model invocations**. These include 23 uninterrupted
runs, 72 chain segments, 32 moisture-loading probes, five idealized legacy-clock
resumes, 14 rejected schedule or clock probes, two runs with extra atmospheric
records and two runs ending between events. The probes retain separate
diagnostics and reports.

The cases check **602 checkpoint files** against the expected field inventory,
finite state, REAL64 fuel storage, clock, perimeter state and moisture lifecycle.
The 15 integer-step Anderson cases check 450 files across five layouts.
Two SB40 cases add 60 files. Six fractional cases add 92 files. For the
fractional cases, serial and hybrid each check uninterrupted and segmented
sets of 8, 9 and 6 checkpoints.
Final fuel state must contain a signal that would be lost with REAL32 storage.
Moisture bounds `(0,1)` describe these dry-forcing cases, not a general model bound.

The **441 continuity file comparisons** check 140 output files and 301
checkpoints. Five accepted moisture-legacy checkpoints and 40 idealized
legacy-clock checkpoints add 45 comparisons, for **486 comparisons** overall.
Checkpoint physical state is compared exactly; regular output retains its
existing field policies. Independent execution-layout comparisons total 16.
See [restart continuity](doc/restart.md) and [fractional event
schedules](doc/scheduling.md) for the schedules and schema assumptions.

Earlier counts for the integer-step configurations are preserved in the
[validation history](doc/validation.md); they describe their recorded revisions,
not the expanded selection above.

## Python style

Use Google-based YAPF formatting, four-space indentation, an 80-column target,
descriptive names, blank lines between logical operations, and comments explaining
scientific choices. YAPF is a development dependency, not a runtime dependency.
The [contributor guide](doc/contributing.md#style-and-python-checks) gives the
formatting and unit-test commands. Agents must also read [AGENTS.md](AGENTS.md).
