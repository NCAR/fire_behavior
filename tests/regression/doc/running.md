# Running regression tests

[Documentation index](../README.md)

## GNU Strict builds

Use `--build-type=Strict` (or `--build-type=strict`) for the GNU configuration
used by GitHub regression checks. Direct CMake builds use
`-DCMAKE_BUILD_TYPE=Strict`. This selects `-O2` with
`-fno-fast-math -ffp-contract=off -fprotect-parens -frounding-math` for Fortran,
including the external ESMX driver. Release remains the default; Release,
Debug, and RelWithDebInfo retain their existing flags.

For example, inside a Derecho compute allocation:

```bash
./compile.sh --env-auto --build-type=Strict --esmx --test-suite=pr
```

This command tests the MPI build, including NUOPC and ESMX. The full matrix
also requires separate serial, OpenMP, and hybrid builds. Use the same
`--build-type=Strict` for each. The supplied PBS template loads the validated
Derecho GNU environment and uses Strict for all four builds, with the shared
GitHub baseline enabled. `Strict` requires GNU Fortran; the build-type option
alone does not change modules. Agreement with the GitHub baseline was demonstrated for the
tested GNU environments, not for every compiler or library combination.

### Reference selection

`Strict` defaults to `tests/regression/baselines/github-pr` for every
parallel configuration, including coupled hybrid. No separate OpenMP reference
is needed. `--reference=DIRECTORY` selects another approved reference;
`--no-reference` deliberately disables historical comparisons and prints a
warning. Other build types warn and run without a reference unless one is supplied.
Physical and cross-execution checks remain active when no reference is selected.

With direct CMake, `-DCFBM_REFERENCE=AUTO` selects this build-type default,
`-DCFBM_REFERENCE=/absolute/directory` overrides it, and
`-DCFBM_REFERENCE:STRING=` disables historical comparison. `compile.sh` resets
this selection on every invocation, so a cached override does not carry over
when the command changes. The bundled reference covers the original 36 small `pr` cases; fractional
configurations use exact timing/forcing and same-revision checks instead;
`full` needs its own reference or an intentional `--no-reference` run.

### Coupled hybrid runs

For standalone, NUOPC, and ESMX with four MPI ranks and four OpenMP threads
per rank, use at least 16 allocated CPUs and a separate build directory:

```bash
./compile.sh --env-auto --build-type=strict --openmp-on --esmx \
    --test-suite=pr \
    --build-dir="$PWD/build/hybrid-strict" \
    --prefix="$PWD/install/hybrid-strict"
```

This selects five standalone cases and six coupled terrain cases for a total
of 11 runs. The complete four-build PR matrix has 48 runs and 55 cross-execution
comparisons. The shared `github-pr` reference retains the original 36 names;
the additional fractional-step cases have no stored reference.

## Run a suite

All commands below start at the repository root. Define the scratch root once:

```bash
TEST="/glade/derecho/scratch/$USER/tmp"
```

Use a Python environment with NumPy, netCDF4, and PyYAML. CI installs the
versions pinned in [requirements.txt](../requirements.txt). On NCAR HPC systems,
run builds and model integrations in a PBS allocation. The defaults are
`build/` and `install/` inside the checkout, both ignored by Git. Use fresh
paths for distinct configurations; external scratch paths remain supported:

```bash
./compile.sh --mpi-off --build-dir="$TEST/build/serial" \
    --prefix="$TEST/install/serial"

python -B tests/regression/regression.py suite --suite quick \
    --build-dir="$TEST/build/serial" \
    --run-root="$TEST/results"
```

Earlier Casper standalone/NUOPC checks used `ncarenv/25.10 intel/2025.2.1
openmpi/5.0.8 netcdf/4.9.3 esmf-mpi/8.9.1`. That combination does not establish
a working Casper ESMX link. For the complete Derecho build, including ESMX, use
`ncarenv/25.10 intel/2025.2.1 ncarcompilers/1.2.0 cray-mpich/8.1.32
netcdf-mpi/4.9.3 esmf-mpi/8.9.1 cmake/3.31.8`. The parallel NetCDF module loads
matching parallel HDF5 libraries. Mixing serial NetCDF/HDF5 with this MPI ESMF
can cause unresolved HDF5 symbols when linking ESMX.

The build/launch separation is the same as in the legacy suite. `compile.sh`
chooses whether MPI and OpenMP are compiled in. The case runner launches the
resulting executable with the rank count and `OMP_NUM_THREADS` from the
`executions` section of `cases.yaml`. The model/coupler derives the MPI domain
layout from its communicator; `num_tiles` and `tile_strategy` in the rendered
namelist control the within-rank tiles. Compilation does not select rank counts
or domain decomposition. CI now builds four configurations explicitly so each
parallel mode is exercised.

### Build configurations

| Configuration | `compile.sh` options |
| --- | --- |
| Serial | `--mpi-off` |
| OpenMP | `--mpi-off --openmp-on` |
| MPI | Default |
| MPI and OpenMP | `--openmp-on` |
| NUOPC | `--nuopc` |
| ESMX and NUOPC | `--esmx` |

Pass `--build-dir` more than once to run a suite across those builds and compare
the resulting layouts. Python does not configure or build executables. A build
with NUOPC or ESMX also retains its standalone tests.

## Select tests by name

Configurations select explicit scientific settings; scales select the domain and
schedule. These are distinct from the compiled build and runtime execution.
See [configuration.md](configuration.md) for resolution order and examples.

```bash
python -B tests/regression/regression.py suite --suite pr \
    --case terrain --configuration u3d --driver nuopc --execution mpi4 \
    --build-dir="$TEST/build/nuopc" \
    --run-root="$TEST/results"
```

`--test` selects one exact CTest name. `--suite unit` runs unit tests. No
selection accepts regex syntax. Internally, Python reads CTest's JSON listing
and supplies a numeric list of selected tests to CTest.

`--suite` accepts **six values**. `--test` accepts **any exact CTest name
registered in the selected build**, so its available names depend on the build
configuration.

The suite options are defined in [regression.py](../regression.py):

| Option | Tests selected |
|---|---|
| `quick` | Default. Unit tests plus the four default case/configuration combinations in serial, and both terrain wind configurations with `omp4`, `mpi4`, or `hybrid4`, where supported. |
| `pr` | Unit tests, the four default case/configuration combinations, and the rounded fractional-step terrain configuration across `serial`, `omp1`, `omp4`, `mpi1`, `mpi4`, and `hybrid4`, where supported. |
| `full` | Unit tests plus the larger experiments: 320 × 320 grids, 3600 s integrations, both method pairs `(9,4)` and `(2,4)`, and the additional `mpi8` execution. Requires `CFBM_FULL_TESTS=ON`. |
| `unit` | Unit Fortran tests and the Python harness tests. No generated fire-case integrations. |
| `restart` | Moisture initialization unit checks, Python harness checks, and standalone continuous/restarted cases in serial, OpenMP, MPI, and hybrid layouts. Includes fractional restart phase, legacy clock metadata, and schedule rejection checks. See [restart continuity](restart.md) and [event schedules](scheduling.md). |
| `legacy` | Original tests registered by the legacy build route. |

These selections follow [cases.yaml](../cases.yaml). Each build contributes only
the executions it supports, such as serial or MPI. **`full` selects only the
larger experiments.**

GitHub CI runs `pr` and `restart` consecutively using the same serial, OpenMP,
MPI and hybrid builds. Both suites run even if one fails, and either failure
fails the regression check. Their separate `summary.json` files, JUnit reports,
model logs and outputs are included in the test-evidence artifact. Restart
comparisons use the uninterrupted run from the same revision; the existing
`github-pr` baseline remains specific to `pr`.

Enable their registration in an appropriately sized allocation:

```bash
cmake -S . -B "$TEST/build/mpi" -DCFBM_FULL_TESTS=ON
```

Full tests are absent from ordinary registration. The one-hour PBS template is sized for small-scale configurations,
not the full campaign.

For `--test`, list every available name in a particular build without running
tests:

```bash
ctest --test-dir "$TEST/build/mpi/tests" -N
```

The valid names for `--test` fall into three groups:

### Generated model tests

Names follow this convention:

```text
<driver>_<case>_<configuration>_<scale>_<execution>
```

| Component | Values |
|---|---|
| Driver | `standalone`, `nuopc`, `esmx` |
| Case | `circle`, `fuels`, `terrain` |
| Configuration | `base`, `godunov` for circle/fuels; `u10m`, `u3d`, `godunov10m`, `godunov3d` for terrain |
| Scale | `small`, `large` |
| Execution | `serial`, `omp1`, `omp4`, `mpi1`, `mpi4`, `mpi8`, `hybrid4` |

NUOPC and ESMX register only the terrain case with its selected configurations. `mpi8` is available only for
full experiments. Execution choices must match the build: serial, OpenMP, MPI,
or hybrid. These rules are implemented in [config.py](../config.py).

Examples:

```text
standalone_circle_base_small_serial
standalone_terrain_u3d_small_omp4
nuopc_terrain_u10m_small_mpi4
esmx_terrain_godunov3d_large_mpi8
```

### Unit tests

These are unit tests for an existing Fortran program or Python script. They have
exact names, as registered in [unit/CMakeLists.txt](../../unit/CMakeLists.txt)
and [regression/CMakeLists.txt](../CMakeLists.txt):

```text
regression_python
*_unit
namelist_broadcast_mpi
```

Here `*_unit` describes a naming pattern, not a literal selector. Copy the
complete name from the CTest listing when using `--test`. `regression_python`
tests **the Python regression harness**: input generation, configuration, output
checks, comparisons, and reporting. Core coverage contains **48 Python tests**
across two files and does not launch the Fortran model.

| Area | What it checks |
|---|---|
| Configuration | Rejects misspelled settings, duplicate YAML keys, unsupported method pairs, misaligned output times, and scientific overrides hidden in execution settings. |
| Namelist and ESMX configuration | Checks exact namelist rendering, wind interpolation selection, MPI PET assignments, and simulation stop time. |
| Generated inputs | Checks reproducibility, fuel categories, perimeter initialization, terrain, forcing records, required NetCDF fields, and double-precision atmospheric coordinates. |
| Wind fields | Checks WRF staggering and vertical heights, terrain-dependent wind scaling, and rejection of incorrect, uniform, excessive, or locally missing winds. |
| Test selection and resources | Checks exact-name selection and CPU accounting for ranks × threads. |
| Numerical comparisons | Exercises relative tolerance, zero references, tolerance boundaries, bitwise static-field checks, NaNs, infinities, missing-data masks, and empty valid-data sets. |
| Comparison policy | Checks cross-driver roughness tolerance, exact fuel categories, comparisons across execution layouts, and rejection of incompatible scientific settings. |
| Failure detection and reporting | Checks rejection of corrupted or unapproved references, extra output files, and a successful process exit with no outputs; also exercises JSON reporting. |
| Restart chains | Checks checkpoint precision, state and metadata validity, segment schedules, and preservation of forcing across segments. |

The implementation is in
[python_harness_test.py](../tests/python_harness_test.py) (31 core tests) and
[generator_comparator_test.py](../tests/generator_comparator_test.py) (17
tests).

These tests use generated inputs and small synthetic output files. Passing them
supports confidence in the testing infrastructure; validating model integration
and scientific output requires the generated model tests.

`namelist_broadcast_mpi` requires an MPI build. `regression_python` is
registered by the generated test system and runs both Python test files.

### Legacy tests

The original names are `test7`, `test8`, `test7esmf`, `test8esmf`, `test7esmx`,
`test8esmx`, and `testx`, subject to the enabled coupling capabilities. They
require the legacy test system. See [legacy
instructions](../../legacy/README.md).

## Exact selection overrides the suite

**`--test` overrides the suite-label selection**. For example, `--test
regression_python` selects that test even if `--suite` remains at its default,
`quick`. Any supplied `--case`, `--configuration`, `--scale`, `--driver`, or `--execution` filters still
apply. See [run_suite.py](../run_suite.py).

## Shared Python on Casper and Derecho

The harness requires Python 3.11 or newer, matching the pinned NumPy requirement.
CMake rejects older interpreters before building or running tests.

On Derecho, `--env-auto` selects the shared `npl-2026a` Python explicitly,
while retaining the profile's GNU compiler and Cray MPI modules. It does not
activate NPL or add its MPI wrappers to `PATH`. In a compute allocation:

```bash
./compile.sh -t -x --clean --env-auto
```

`--clean` removes the selected build directory and configures it again. The
Python selection is supplied on every configure, so it survives `--clean`
and replaces an older interpreter cached by a previous run. Omit `--clean`
to keep existing build artifacts.

To choose another compatible interpreter, export `CFBM_PYTHON` before running
`compile.sh` or `compile_legacy.sh`. This overrides the Derecho default and
is also honored without `--env-auto`.

Both systems provide the centrally maintained `npl-2026a` environment:

```bash
module load conda
conda activate npl-2026a
```

This supplies Python 3.13.11, NumPy 2.3.5, netCDF4 1.7.4, and PyYAML 6.0.3. The
three harness dependencies match the pinned CI versions. No personal Conda
installation or package installation into the shared environment is needed.

For Python-only checks, keep this environment active. For model builds and
integrations, capture its interpreter and deactivate it first: NPL also ships
MPI wrappers and a launcher, which must not replace the model's module-provided
MPI installation. With the model's compiler/MPI/NetCDF/ESMF modules loaded:

```bash
module load conda
conda activate npl-2026a
export CFBM_PYTHON=$(command -v python)
conda deactivate

./compile.sh --nuopc --build-dir="$TEST/build/mpi" \
    --prefix="$TEST/install/mpi"
"$CFBM_PYTHON" -B tests/regression/regression.py suite --suite quick \
    --build-dir="$TEST/build/mpi" --run-root="$TEST/results"
```

Use fresh build directories when changing MPI installations. The CMake cache
must identify the model's MPI wrappers/libraries and launcher, with only
`Python3_EXECUTABLE` pointing into NPL. CTest records that Python path for its
generated cases and Python tests.

YAPF is not installed in this shared environment and is not needed for these
tests. The separate CI formatting job installs it from `requirements-style.txt`.

The shared netCDF4 package uses MPI-enabled libraries that can initialize MPI on
import. Run harness Python checks, CMake configuration, and model cases inside a
PBS allocation when using this environment. Do not combine the shared Python
libraries with a personal Conda `LD_LIBRARY_PATH`. The Python subprocess exits
before CTest launches each model process; retain the model's matching compiler,
MPI, NetCDF, and ESMF module stack for its executable.

Validated environments and numerical results are recorded separately in
[validation history](validation.md).

## Submit on Derecho

Use [submit_derecho.pbs](../submit_derecho.pbs) from a clean, committed
checkout. Set `PBS_ACCOUNT` to your authorized allocation before submission. The
account is supplied on the command line because PBS directive comments do not
expand shell variables.

```bash
# Run from the repository root, with PBS_ACCOUNT already exported.
: "${PBS_ACCOUNT:?Set PBS_ACCOUNT to your authorized allocation}"
qsub -A "$PBS_ACCOUNT" tests/regression/submit_derecho.pbs
```

The script uses `$USER` to define `TEST="/glade/derecho/scratch/$USER/tmp"` and
creates `$TEST/cfbm_<shortCommitHash>_<YYYYMMDD>`. The date is the job start
date. It refuses an existing directory, preserving earlier evidence. To rerun
the same commit on the same date, rename the previous directory without deleting
it, then resubmit. Avoid concurrent submissions of the same commit/date.

The job clones the local repository, checks out the revision present when the
job starts, loads `env/derecho/gnu-12.2.0`, and builds four Strict configurations.
The `pr` suite includes unit checks, 48 model runs, 55 cross-execution comparisons and
36 comparisons against the approved `github-pr` baseline. The environment uses
GNU 12.2, Cray MPICH 8.1.25, NetCDF 4.9.2, ESMF 8.5.0, and shared NPL Python.
The build loop calls `compile.sh` once per configuration; each call builds only
that configuration. After all four builds finish, one suite invocation selects
their tests and compares the outputs. Settings are grouped near the top of the
template.
Set `SUITES=(pr restart)` to run both CI suites and retain separate reports.
The template runs only the generated regression harness. Legacy investigations
use `compile_legacy.sh` separately with their own build/install directories.

The requested queue is `develop`, which routes CPU jobs to `cpudev`. The
one-node, one-hour allocation covers the sequential small-scale workflow,
including four MPI ranks × four OpenMP threads. This template is for Derecho.
Casper needs its own queue/resource directives and OpenMPI module stack.

The scratch directory contains `validate.log`, build/configuration logs,
`suite-status.txt`, `results/<suite>-<unique>/summary.json`, individual case
outputs, and baseline-comparison reports. PBS also writes its usual joined output
file in the submission directory unless `qsub -o` selects another existing
location. Build failure stops the job. Test failure is collected and causes a
nonzero final job status.
