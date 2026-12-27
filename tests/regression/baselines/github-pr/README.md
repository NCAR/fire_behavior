# GitHub PR-suite baseline

Maria Frediani approved the four additional Scott and Burgan (SB40) cases
on 2026-12-26 after comparing [GitHub Actions run 52009261734](https://github.com/NCAR/fire_behavior/actions/runs/52009261734)
with Derecho job `8715727.desched1`. The 39 Anderson cases retain their
previously approved settings and outputs byte for byte.

## Current reference

The [manifest](reference.json) records clean source revision
`0d1d331ae89bc0ee0fd0b1c3291a031a37409705` and checksums for 43 settings
files and 117 NetCDF history files. Only the approval status changed in
the generated manifest. The [build environment](environment.txt) matches
the previous GitHub run apart from the source revision.

The SB40 terrain case runs with standalone serial, standalone hybrid,
NUOPC and ESMX configurations. Each saves six outputs at 12 s intervals
from 0 through 60 s. The moisture model updates the dead fuel classes.
Live herbaceous and woody moisture remain at 0.75 and 0.60 kg/kg,
respectively. All 40 burnable models released sensible and latent heat
during the integration. All six nonburnable codes retained zero heat flux.

All 2,223 fields matched bitwise between GitHub and Derecho for the same
case, execution configuration and time. This includes 456 SB40 fields.
The maximum SB40 difference across drivers was 0.000129% in latent heat
flux at 48 s, within the 0.01% tolerance. Both systems passed 433 continuous
and 75 restart CTests during candidate generation. Restart comparisons use
uninterrupted and segmented runs from the same build.

## Previous Anderson approval

Maria Frediani approved the Anderson reference on 2026-12-25 after comparing the
GitHub and Derecho candidates for the Anderson dry-mass correction in
[PR #76](https://github.com/NCAR/fire_behavior/pull/76), stacked on the
fractional scheduling changes in [PR #65](https://github.com/NCAR/fire_behavior/pull/65).

### Source and coverage

- [GitHub Actions run 51897846189](https://github.com/NCAR/fire_behavior/actions/runs/51897846189)
  generated the candidate from clean revision
  `20997ee37ba6ed953decabb371653453b6d63614`.
- The [build environment](environment.txt) records Ubuntu 22.04, GNU Fortran
  11.4.0, Open MPI 4.0.3, NetCDF 4.9.0 and ESMF 8.5.0. All four builds used
  GNU Strict.
- The 36 integer-step cases save output at 0 and 60 s. The three rounded
  timestep cases use standalone serial, NUOPC with one MPI rank and ESMX with
  one MPI rank. Each saves seven outputs at 12 s intervals from 0 through 72 s.
- The previous manifest identified the generating revision and
  recorded checksums for 93 NetCDF files and 39 scientific settings files.
  Only the approval status changed in that manifest.

### Scientific review

Anderson surface loads already represent dry fuel. The corrected model uses
the dry load in spread and the consumed dry mass in heat release. At fixed
consumption, both heat fluxes increase by a factor of `1 + M`, where `M` is
the mass of fuel water per unit dry mass. Changes in spread can also change
the amount of fuel consumed during a step.

Compared with the earlier reference from
[run 38648160726](https://github.com/NCAR/fire_behavior/actions/runs/38648160726),
all 36 original settings and initial files are byte-identical. At 60 s, each
case differs in seven fields. The level set and fire area change with spread.
Remaining and consumed fuel fractions, sensible and latent heat fluxes, and
emissions respond to the changed loading and consumption. All other fields
match bitwise. The [comparison rules](../../doc/comparison.md) are unchanged.

### Independent checks

The GitHub candidate workflow and Derecho job `8703502.desched1` each passed
401 continuous-suite CTests and 73 restart-suite CTests. Both runs passed 42
execution comparisons in the continuous suite and 15 in the restart suite.
The 39 scientific settings matched across systems. All 1,767 field records in
the 93 history files were bitwise equal. All 132 payload checksums verified
in each candidate. The restart checks compare uninterrupted and segmented
runs from the same build and contribute no files to this reference.

## Selection

GNU Strict selects this directory automatically. See the
[reference procedure](../../doc/references.md) for generation, approval and
future replacement.
