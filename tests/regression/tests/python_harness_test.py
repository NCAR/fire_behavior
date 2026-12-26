#!/usr/bin/env python3
# Created on 2026-10-02. Developed by the CFBM development team.
# run python -B -m unittest discover -s tests/regression/tests -p '*_test.py' -v
"""This file tests the Python harness itself.

Its checks include rejecting misspelled settings, generating correctly
staggered winds, selecting exact test names, rejecting damaged references,
and detecting missing model output.

These tests create small input/output files without running the Fortran model.
Each test_* method checks one behavior. setUp gives every test a fresh case
configuration and artifact directory; assert* calls describe the expected result.
"""
from __future__ import annotations

import json
import datetime as dt
import os
from pathlib import Path
import shutil
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import netCDF4
import numpy as np

MODULE_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(MODULE_ROOT))

from check_outputs import check_sb40_history, check_surface_wind, check_wind_profile, expected_output_names, check_forcing_history
from config import load_yaml, registrations, resolve_spec, resolved_clock
from generate_inputs import generate_inputs
from reference import compare_reference, verify_reference
from render_namelist import render_namelist
from run_case import run_case, write_esmx_config
from run_suite import select_tests
from restart import (check_checkpoint, checkpoint_fields, compare_checkpoint,
                     run_restarts, segment_names)

# CTest supplies a directory under the build tree. Direct Python invocations
# must supply CFBM_TEST_TMP, so artifacts never go to a developer's home/scratch.
SCRATCH = os.environ.get("CFBM_TEST_TMP")


class PythonHarnessTests(unittest.TestCase):
    """Exercise real input files with synthetic process and output evidence."""

    def setUp(self) -> None:
        """Retain each test's artifacts in a unique scratch directory."""
        if not SCRATCH:
            raise RuntimeError(
                "Set CFBM_TEST_TMP to an artifact directory outside the source tree"
            )
        root = Path(SCRATCH).expanduser().resolve()
        if root.is_relative_to(
                MODULE_ROOT.parents[1]) and not root.is_relative_to(
                    MODULE_ROOT.parents[1] / "build"):
            raise ValueError(
                "Keep Python test artifacts in build/ or outside the checkout")
        root.mkdir(parents=True, exist_ok=True)
        self.root = Path(
            tempfile.mkdtemp(prefix=self._testMethodName + "-", dir=root))
        self.document = load_yaml(MODULE_ROOT / "cases.yaml")

    #------------------------------------------------------------------------
    # Scientific configuration
    #------------------------------------------------------------------------

    def test_fractional_schedule_resolution(self) -> None:
        """Accept reported fractional/rounded inputs and reject a partial fire step."""
        expected = {"03": (3, 10), "rounded": (2, 9), "nested": (5, 18)}
        for name, ratio in expected.items():
            spec = resolve_spec(self.document, "terrain", "small",
                                "schedule_" + name, "serial")
            self.assertEqual(resolved_clock(spec), ratio)
        config = self.document["cases"]["terrain"]["configurations"][
            "schedule_03"]
        config["namelist"]["time"]["interval_output"] = 13
        with self.assertRaisesRegex(ValueError, "integer number"):
            resolve_spec(self.document, "terrain", "small", "schedule_03",
                         "serial")

    def test_forcing_history_detects_stale_record(self) -> None:
        """A repeated middle record must fail even when the final record is correct."""
        spec = resolve_spec(self.document, "terrain", "small", "schedule_03",
                            "serial")
        for name in expected_output_names(spec):
            date = dt.datetime.strptime(name[len("fire_output_"):-3],
                                        "%Y-%m-%d_%H:%M:%S")
            origin = dt.datetime.strptime(spec["start"], "%Y-%m-%d_%H:%M:%S")
            second = int((date - origin).total_seconds())
            record = max(0, second - 1) // 18 * 18
            fraction = record / 72
            with netCDF4.Dataset(self.root / name, "w") as dataset:
                dataset.createDimension("x", 1)
                for field, value in (("fire_t2", 300 + 2 * fraction),
                                     ("fire_q2", 0.008 - 0.004 * fraction)):
                    dataset.createVariable(field, "f4", ("x",))[:] = value
        self.assertTrue(check_forcing_history(self.root, spec)["pass"])
        middle = self.root / expected_output_names(spec)[2]
        with netCDF4.Dataset(middle, "a") as dataset:
            dataset["fire_t2"][:] = 300
        self.assertFalse(check_forcing_history(self.root, spec)["pass"])

    def test_execution_cannot_change_science(self) -> None:
        """Reject scientific overrides hidden in a rank/thread definition."""
        self.document["executions"]["mpi4"]["inputs"] = {"grid": {"nx": 8}}
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "terrain", execution="mpi4")

    def test_case_configuration_and_large_scale_precedence(self) -> None:
        """Retain case physics when changing domain size and simulation length."""
        spec = resolve_spec(self.document, "terrain", "large", "godunov3d",
                            "mpi8")
        self.assertEqual(spec["inputs"]["grid"]["nx"], 320)
        self.assertEqual(spec["namelist"]["fire"]["wind_vinterp_opt"], 0)
        self.assertEqual(spec["namelist"]["fire"]["fire_upwinding"], 2)
        self.assertEqual(len(expected_output_names(spec)), 5)

    def test_misspelled_option_is_rejected(self) -> None:
        """Reject an option that would otherwise silently use its default."""
        self.document["cases"]["terrain"]["namelist"]["fire"][
            "wind_vinter_opt"] = 0
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "terrain")

    def test_output_schedule_is_aligned(self) -> None:
        """Reject output times that cannot coincide with the 4 s timestep."""
        self.document["defaults"]["namelist"]["time"]["interval_output"] = 7
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "circle")

    def test_fractional_model_timestep_remains_supported(self) -> None:
        """Allow subsecond integration steps when saved times align exactly."""
        self.document["cases"]["circle"]["namelist"] = {"time": {"dt": 0.5}}
        spec = resolve_spec(self.document, "circle")
        self.assertEqual(spec["namelist"]["time"]["dt"], 0.5)
        self.assertEqual(len(expected_output_names(spec)), 2)
        self.assertIn("dt=0.5", render_namelist(spec))

    def test_deferred_method_is_rejected(self) -> None:
        """Keep method (4,5) outside the currently reviewed experiments."""
        self.document["cases"]["circle"]["configurations"]["base"] = {
            "namelist": {
                "fire": {
                    "fire_upwinding": 4,
                    "fire_upwinding_reinit": 5
                }
            }
        }
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "circle")

    def test_duplicate_yaml_key_is_rejected(self) -> None:
        """Do not silently overwrite a repeated scientific setting."""
        path = self.root / "duplicate.yaml"
        path.write_text("grid: 1\ngrid: 2\n")
        with self.assertRaises(ValueError):
            load_yaml(path)

    #------------------------------------------------------------------------
    # Generated inputs and output checks
    #------------------------------------------------------------------------

    def test_plain_namelist_and_esmx_clock(self) -> None:
        """Use one resolved clock for both namelist and ESMX configuration."""
        spec = resolve_spec(self.document,
                            "terrain",
                            configuration="u3d",
                            execution="mpi4")
        text = render_namelist(spec)
        self.assertIn("wind_vinterp_opt=0", text)
        self.assertNotIn("{", text)
        path = self.root / "esmxRun.yaml"
        write_esmx_config(path, spec)
        config = load_yaml(path)
        self.assertEqual(config["FIRE"]["petList"], [0, 1, 2, 3])
        self.assertEqual(config["ESMX"]["App"]["stopTime"],
                         "2020-01-01T00:01:00")

    def test_generated_wind_staggering_and_heights(self) -> None:
        """Confirm staggered U/V and the prescribed terrain-relative interfaces."""
        spec = resolve_spec(self.document, "terrain", configuration="u3d")
        spec["inputs"]["atmosphere"]["wind_terrain_gradient_per_m"] = 0.0
        generate_inputs(spec, self.root)
        with netCDF4.Dataset(self.root / "wrf.nc") as dataset:
            # WRF U/V stagger on different horizontal axes. Heights are
            # interfaces above terrain, derived with the reader's gravity.
            self.assertEqual(dataset["U"].shape, (16, 4, 75, 76))
            self.assertEqual(dataset["V"].shape, (16, 4, 76, 75))
            np.testing.assert_array_equal(dataset["U"][0, :, 0, 0],
                                          [10, 14, 18, 22])
            z = (dataset["PH"][0, :, 30, 30] +
                 dataset["PHB"][0, :, 30, 30]) / 9.81
            np.testing.assert_allclose(z - z[0], [0, 20, 60, 120, 200],
                                       atol=0.0002)

    def test_wind_check_rejects_10m_values_in_3d_run(self) -> None:
        """A successful process must not pass with the wrong wind representation."""
        spec = resolve_spec(self.document, "terrain", configuration="u3d")
        spec["inputs"]["atmosphere"]["wind_terrain_gradient_per_m"] = 0.0
        spec["namelist"]["fire"]["fire_wind_height"] = 20.0
        path = self.root / "wind.nc"
        with netCDF4.Dataset(path, "w") as dataset:
            dataset.createDimension("x", 2)
            dataset.createVariable("fz0", "f4", ("x",))[:] = [0.05, 0.25]
            for name, value in (("uf", 12.), ("vf", 8.)):
                dataset.createVariable(name, "f4", ("x",))[:] = value
        self.assertTrue(check_wind_profile(path, spec)["pass"])
        # Replace the expected interpolated U=12 m/s with the 10 m input.
        # This must fail even though the file remains valid NetCDF.
        with netCDF4.Dataset(path, "a") as dataset:
            dataset["uf"][:] = 10.
        self.assertFalse(check_wind_profile(path, spec)["pass"])

    def test_surface_log_profile_uses_cell_roughness(self) -> None:
        """Distinguish 6.096 m winds from raw 10 m and 20 m controls."""
        spec = resolve_spec(self.document, "terrain", configuration="u3d")
        spec["inputs"]["atmosphere"]["wind_terrain_gradient_per_m"] = 0.0
        self.assertEqual(spec["namelist"]["fire"]["fire_wind_height"], 6.096)
        path = self.root / "surface_profile.nc"
        roughness = np.array([0.05, 0.10, 0.25])
        # This closed-form solution tests the surface branch independently
        # of the generator and uses deliberately different roughness cells.
        wind = 10 * np.log(6.096 / roughness) / np.log(10 / roughness)
        with netCDF4.Dataset(path, "w") as dataset:
            dataset.createDimension("x", 3)
            dataset.createVariable("fz0", "f4", ("x",))[:] = roughness
            for name in ("uf", "vf"):
                dataset.createVariable(name, "f4", ("x",))[:] = wind
        self.assertTrue(check_wind_profile(path, spec)["pass"])
        for incorrect in (10.0, 12.0, 4.0):
            with netCDF4.Dataset(path, "a") as dataset:
                dataset["uf"][:] = incorrect
            self.assertFalse(check_wind_profile(path, spec)["pass"])
        with netCDF4.Dataset(path, "a") as dataset:
            dataset["uf"][:] = wind
            dataset["fz0"][0] = 0.0
        self.assertFalse(check_wind_profile(path, spec)["pass"])

    def test_terrain_configurations_share_generated_winds(self) -> None:
        """Both wind choices read the same fixture containing U10/V10 and U/V."""
        contents = []
        for configuration in ("u10m", "u3d"):
            directory = self.root / configuration
            directory.mkdir()
            spec = resolve_spec(self.document,
                                "terrain",
                                configuration=configuration)
            generate_inputs(spec, directory)
            contents.append((directory / "wrf.nc").read_bytes())
        self.assertEqual(*contents)

    def test_native_fuel_map_and_controls(self) -> None:
        """All groups must reach the perimeter, including nonburnable codes."""
        spec = resolve_spec(self.document, "terrain", configuration="sb40")
        generate_inputs(spec, self.root)
        with netCDF4.Dataset(self.root / "geo_em.d01.nc") as geo:
            codes = geo["NFUEL_CAT"][0]
            self.assertEqual(
                set(codes[geo["lfn_init"][:] <= 0]), {
                    *range(101, 110), *range(121, 125), *range(141, 150),
                    *range(161, 166), *range(181, 190), *range(201, 205), 14,
                    91, 92, 93, 98, 99
                })
        # Both configurations must pass distinct live moistures to the model.
        # Using the woody default (0.90) would hide a missing namelist read.
        restart = resolve_spec(self.document,
                               "terrain",
                               configuration="sb40_restart")
        for case in (spec, restart):
            text = render_namelist(case)
            for option in ("fuel_opt=2,", "fmoist_run=.true.",
                           "fuelmc_g_live=0.75,", "fuelmc_g_woody=0.6,"):
                self.assertIn(option, text)
        fuel = self.document["cases"]["terrain"]["configurations"]["sb40"][
            "inputs"]["fuel"]
        for code in (1, 94, 101.5, 205):
            fuel["categories"][0] = code
            with self.subTest(code=code), self.assertRaisesRegex(
                    ValueError, "Invalid SB40"):
                resolve_spec(self.document, "terrain", configuration="sb40")

    def test_native_moisture_and_heat_signals(self) -> None:
        """Reject a frozen post-initialization field or heat over water."""
        spec = resolve_spec(self.document, "terrain", configuration="sb40")
        generate_inputs(spec, self.root)
        with netCDF4.Dataset(self.root / "geo_em.d01.nc") as geo:
            codes = geo["NFUEL_CAT"][0]
        for index, name in enumerate(expected_output_names(spec)):
            path = self.root / name
            with netCDF4.Dataset(path, "w") as ds:
                ds.createDimension("y", codes.shape[0])
                ds.createDimension("x", codes.shape[1])
                for field in ("nfuel_cat", "fmc_g", "fgrnhfx", "fgrnqfx"):
                    ds.createVariable(field, "f4", ("y", "x"))
                ds["nfuel_cat"][:] = codes
                ds["fmc_g"][:] = 0.08 if index == 0 else 0.12
                for field in ("fgrnhfx", "fgrnqfx"):
                    ds[field][:] = (codes >= 101).astype("f4")
        self.assertFalse(
            check_sb40_history(self.root, spec)["moisture_evolved"])
        with netCDF4.Dataset(path, "r+") as ds:
            ds["fmc_g"][0, 0] = 0.10
        self.assertFalse(check_sb40_history(self.root, spec)["reasons"])
        with netCDF4.Dataset(path, "r+") as ds:
            water = np.argwhere(codes == 98)[0]
            ds["fgrnqfx"][tuple(water)] = 1.
        self.assertIn("nonburnable",
                      check_sb40_history(self.root, spec)["reasons"][0])

    def test_explicit_suites_preserve_execution_coverage(self) -> None:
        """Keep all four builds and both coupled entry points in the matrices."""
        records = []
        for build in ("serial", "omp", "mpi", "hybrid"):
            drivers = ["standalone", "nuopc", "esmx"
                      ] if build in ("mpi", "hybrid") else ["standalone"]
            records.extend(registrations(self.document, build, drivers))
        for suite, count in (("quick", 18), ("pr", 43), ("full", 88)):
            selected = [r for r in records if suite in r["labels"]]
            self.assertEqual(len(selected), count)
            self.assertEqual({r["case"] for r in selected},
                             {"circle", "fuels", "terrain"})
        # Compare both coupled drivers with a single serial integration at the
        # rounded timestep. Fractional restarts also cover threaded MPI tiles.
        self.assertNotIn("scheduling", self.document["suites"])
        layouts = {"serial", "omp4", "mpi1", "mpi4", "hybrid4"}
        continuous = {("standalone", "serial"), ("nuopc", "mpi1"),
                      ("esmx", "mpi1")}
        self.assertEqual(
            {(r["driver"], r["execution"])
             for r in records
             if "pr" in r["labels"] and r["configuration"] == "schedule_rounded"
            }, continuous)
        expected = {(config, layout)
                    for config in ("restart_prescribed", "restart_time",
                                   "restart_step")
                    for layout in layouts}
        expected.update((f"schedule_{clock}_restart", layout)
                        for clock in ("03", "rounded", "nested")
                        for layout in ("serial", "hybrid4"))
        # Exercise a shared native map across drivers, and both standalone
        # layouts across a checkpoint split between moisture updates.
        expected.update(
            ("sb40_restart", layout) for layout in ("serial", "hybrid4"))
        self.assertEqual(
            {(r["driver"], r["execution"])
             for r in records
             if "pr" in r["labels"] and r["configuration"] == "sb40"},
            {("standalone", "serial"), ("standalone", "hybrid4"),
             ("nuopc", "mpi4"), ("esmx", "mpi4")})
        restarts = [r for r in records if "restart" in r["labels"]]
        self.assertEqual(len(restarts), 23)
        self.assertEqual(
            {(r["configuration"], r["execution"]) for r in restarts}, expected)
        for record in restarts:
            self.assertEqual(record["labels"], ["restart"])
            self.assertEqual(record["driver"], "standalone")
        args = SimpleNamespace(test=None,
                               suite="pr",
                               case="terrain",
                               execution=None,
                               driver=None,
                               configuration="u3d",
                               scale="small")
        tests = [{
            "name":
                "u10m",
            "properties": [{
                "name":
                    "LABELS",
                "value": [
                    "pr", "case:terrain", "configuration:u10m", "scale:small"
                ]
            }]
        }, {
            "name":
                "u3d",
            "properties": [{
                "name":
                    "LABELS",
                "value": [
                    "pr", "case:terrain", "configuration:u3d", "scale:small"
                ]
            }]
        }]
        self.assertEqual(select_tests(tests, args), [2])

    def test_invalid_execution_groups_are_rejected(self) -> None:
        """Reject empty, overlapping or misspelled groups before selecting a build."""
        cases = self.document["suites"]["restart"]["cases"]
        first, second = cases["terrain"][:2]
        for invalid in ([], [first, first
                            ], [first,
                                {}], [first,
                                      dict(second, executions=["typo"])],
                        [first, dict(first, drivers=["standalone"])
                        ], [dict(first,
                                 drivers=[])], [dict(first, drivers=["typo"])],
                        [dict(first, drivers=["standalone", "standalone"])]):
            with self.subTest(groups=invalid), self.assertRaises(ValueError):
                cases["terrain"] = invalid
                registrations(self.document, "serial", ["standalone"])

    def test_invalid_configuration_and_option_types_are_rejected(self) -> None:
        """Fail on bad suite selections and exact-option misspellings or types."""
        groups = self.document["suites"]["pr"]["cases"]["terrain"]
        groups[0]["configurations"] = ["typo"]
        with self.assertRaises(ValueError):
            registrations(self.document, "serial", ["standalone"])
        self.document = load_yaml(MODULE_ROOT / "cases.yaml")
        self.document["defaults"]["namelist"]["fire"]["wind_vinterp_opt"] = "0"
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "terrain")
        self.document = load_yaml(MODULE_ROOT / "cases.yaml")
        self.document["defaults"]["namelist"]["fire"]["wind_vinter_opt"] = 0
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "terrain")

    def test_terrain_winds_increase_at_each_field_location(self) -> None:
        """Detect face offsets using an independent sinusoidal terrain sample."""
        spec = resolve_spec(self.document, "terrain", configuration="u3d")
        generate_inputs(spec, self.root)
        with netCDF4.Dataset(self.root / "wrf.nc") as dataset:
            # Check an interior sample away from terrain extrema, where a
            # half-cell offset changes the expected component appreciably.
            j, i = 17, 23
            terrain = spec["inputs"]["terrain"]

            def height(x: float, y: float) -> float:
                """Evaluate the configured surface independently of generation."""
                return terrain["base_elevation_m"] + terrain["amplitude_m"] * (
                    np.sin(2 * np.pi * x / terrain["wavelength_x_m"]) *
                    np.sin(2 * np.pi * y / terrain["wavelength_y_m"]))

            x = (i + 0.5 - 2) * spec["inputs"]["grid"]["dx_m"]
            y = (j + 0.5 - 2) * spec["inputs"]["grid"]["dy_m"]
            dx, dy = spec["inputs"]["grid"]["dx_m"], spec["inputs"]["grid"][
                "dy_m"]
            z00, z10 = height(x, y), height(x + dx, y)
            z01, z11 = height(x, y + dy), height(x + dx, y + dy)
            samples = {
                "U": (z00 + z01) / 2,
                "V": (z00 + z10) / 2,
                "U10": (z00 + z10 + z01 + z11) / 4
            }
            for name, elevation in samples.items():
                field = dataset[name][0]
                if field.ndim == 3:
                    field = field[0]
                factor = 1 + 0.001 * (elevation - 1600)
                self.assertAlmostEqual(float(field[j, i]),
                                       10 * factor,
                                       places=5)
                self.assertGreater(float(np.ptp(field)), 2.0)

    def test_terrain_wind_check_rejects_uniform_or_excessive_winds(
            self) -> None:
        """Require variability without claiming one exact interpolation method."""
        spec = resolve_spec(self.document, "terrain", configuration="u3d")
        spec["namelist"]["fire"]["fire_wind_height"] = 20.0
        path = self.root / "variable_wind.nc"
        with netCDF4.Dataset(path, "w") as dataset:
            dataset.createDimension("x", 3)
            dataset.createVariable("fz0", "f4", ("x",))[:] = 0.1
            dataset.createVariable("uf", "f4", ("x",))[:] = [11., 12., 13.]
            dataset.createVariable("vf", "f4", ("x",))[:] = [7.5, 8., 8.5]
        self.assertTrue(check_wind_profile(path, spec)["pass"])
        with netCDF4.Dataset(path, "a") as dataset:
            dataset["uf"][:] = 12.
        self.assertFalse(check_wind_profile(path, spec)["pass"])
        with netCDF4.Dataset(path, "a") as dataset:
            dataset["uf"][:] = [11., 12., 20.]
        self.assertFalse(check_wind_profile(path, spec)["pass"])

    def test_terrain_scaling_cannot_reverse_winds(self) -> None:
        """Reject an excessive gradient before constructing synthetic forcing."""
        self.document["cases"]["terrain"]["inputs"]["atmosphere"][
            "wind_terrain_gradient_per_m"] = 0.01
        with self.assertRaises(ValueError):
            resolve_spec(self.document, "terrain", configuration="u3d")

    def test_surface_wind_cannot_vanish_in_a_patch(self) -> None:
        """Reject partial loss of a prescribed nonzero wind component."""
        spec = resolve_spec(self.document, "terrain")
        path = self.root / "surface.nc"
        with netCDF4.Dataset(path, "w") as dataset:
            dataset.createDimension("x", 4)
            dataset.createVariable("uf", "f4", ("x",))[:] = [4., 4., 0., 4.]
            dataset.createVariable("vf", "f4", ("x",))[:] = 4.
        result = check_surface_wind(path, spec)
        self.assertFalse(result["pass"])
        self.assertEqual(result["invalid_cells"]["uf"], 1)

    #------------------------------------------------------------------------
    # CTest selection and resource accounting
    #------------------------------------------------------------------------

    def test_hybrid_resources_cover_ranks_times_threads(self) -> None:
        """Reserve 16 CPUs for each four-rank, four-thread execution."""
        records = registrations(self.document, "hybrid",
                                ["standalone", "nuopc", "esmx"])
        self.assertTrue(all(record["processors"] == 16 for record in records))
        self.assertEqual({r["driver"] for r in records},
                         {"standalone", "nuopc", "esmx"})

    def test_selection_uses_exact_names(self) -> None:
        """Treat punctuation in a test name literally, without pattern matching."""
        # This is the CTest JSON structure read by the suite selector. Brackets
        # deliberately check that an exact name is not interpreted as a regex.
        tests = [{
            "name":
                "terrain[3d]",
            "properties": [{
                "name": "LABELS",
                "value": ["quick", "case:terrain"]
            }]
        }]
        args = SimpleNamespace(test="terrain[3d]",
                               suite="quick",
                               case="terrain",
                               execution=None,
                               driver=None,
                               configuration=None,
                               scale=None)
        self.assertEqual(select_tests(tests, args), [1])
        args.test = "terrain.*"
        self.assertEqual(select_tests(tests, args), [])

    #------------------------------------------------------------------------
    # Restart configuration, precision, and segmentation
    #------------------------------------------------------------------------

    def test_restart_registration_and_phase(self) -> None:
        """Keep integer-step MPI restart chains and their original output phase."""
        records = registrations(self.document, "mpi",
                                ["standalone", "nuopc", "esmx"])
        selected = [r for r in records if "restart" in r["labels"]]
        # The three integer-step cases retain both one and four MPI ranks.
        self.assertEqual(len(selected), 6)
        self.assertEqual({r["driver"] for r in selected}, {"standalone"})
        self.assertTrue(all("pr" not in r["labels"] for r in selected))
        spec = resolve_spec(self.document,
                            "terrain",
                            configuration="restart_time")
        self.assertEqual(segment_names(spec, 28, 60), [
            "fire_output_2020-01-01_00:00:36.nc",
            "fire_output_2020-01-01_00:00:48.nc",
            "fire_output_2020-01-01_00:01:00.nc"
        ])
        self.assertEqual(segment_names(spec, 0, 4),
                         ["fire_output_2020-01-01_00:00:00.nc"])

    def test_invalid_restart_splits_fail(self) -> None:
        """Reject absent checkpoints, unordered splits, and invalid endpoints."""
        for values in ([], [0], [60], [5], [12, 4], [4, 4], [True], [4.0]):
            with self.subTest(values=values):
                self.document["cases"]["terrain"]["configurations"][
                    "restart_time"]["restart_splits"] = values
                with self.assertRaises(ValueError):
                    resolve_spec(self.document,
                                 "terrain",
                                 configuration="restart_time")

    def _checkpoint(self,
                    path: Path,
                    spec: dict,
                    seconds: int,
                    fuel_dtype: str = "f8") -> None:
        """Write independent small physical-state fixtures with REAL64 signals."""
        with netCDF4.Dataset(path, "w") as dataset:
            for name, size in (("nx", 2), ("ny", 2), ("moisture_class", 5)):
                dataset.createDimension(name, size)
            for name in checkpoint_fields(spec):
                dimensions = ("ny", "moisture_class",
                              "nx") if name == "fmc_gc" else ("ny", "nx")
                kind = fuel_dtype if name in {
                    "fuel_frac", "fuel_frac_burnt_dt"
                } else "f4"
                dataset.createVariable(name, kind,
                                       dimensions)[:] = 0.123456789012345
            origin = dt.datetime(2020, 1, 1)
            for prefix, date in (("start", origin),
                                 ("restart",
                                  origin + dt.timedelta(seconds=seconds))):
                for part in ("year", "month", "day", "hour", "minute",
                             "second"):
                    setattr(dataset, f"{prefix}_{part}", getattr(date, part))
            dataset.itimestep = seconds // 4
            dataset.fire_perimeter_ignited = int(
                spec["namelist"]["fire"]["fire_is_real_perim"] and seconds >= 8)
            fire = spec["namelist"]["fire"]
            dataset.fmc_initialized = 1
            dataset.fmc_initialization_time = 4.0
            dataset.fmoist_freq = fire["fmoist_freq"]
            dataset.fmoist_dt = fire["fmoist_dt"]
            if fire["fmoist_freq"]:
                interval = fire["fmoist_freq"] * 4
                dataset.fmc_fmoist_lasttime = max(
                    4, seconds // interval * interval)
                dataset.fmc_fmoist_nexttime = 0.0
            else:
                last = 4 + (seconds -
                            4) // fire["fmoist_dt"] * fire["fmoist_dt"]
                dataset.fmc_fmoist_lasttime = last
                dataset.fmc_fmoist_nexttime = last + fire["fmoist_dt"]

    def test_native_checkpoint_requires_woody_class(self) -> None:
        """An Anderson-shaped state cannot restart an evolving SB40 run."""
        spec = resolve_spec(self.document,
                            "terrain",
                            configuration="sb40_restart")
        path = self.root / "five_classes.nc"
        self._checkpoint(path, spec, 4)
        with netCDF4.Dataset(path, "r+") as ds:
            ds.sb40_formulation = 1
        result = check_checkpoint(path, spec, 4)
        self.assertIn("Expected 6 moisture classes",
                      " ".join(result["reasons"]))

    def test_checkpoint_detects_real64_loss(self) -> None:
        """Detect both float32 storage and quantization hidden in float64 storage."""
        spec = resolve_spec(self.document,
                            "circle",
                            configuration="restart_prescribed")
        for kind in ("f4", "f8"):
            path = self.root / f"{kind}.nc"
            self._checkpoint(path, spec, 60, kind)
            check = check_checkpoint(path, spec, 60)
            self.assertEqual(check["pass"], kind == "f8", check)
        path = self.root / "f8.nc"
        with netCDF4.Dataset(path, "a") as dataset:
            dataset["fuel_frac"][:] = dataset["fuel_frac"][:].astype("f4")
        self.assertFalse(check_checkpoint(path, spec, 60)["pass"])

    def test_checkpoint_rejects_state_and_metadata_damage(self) -> None:
        """Require class state, clock origin, activation flag, and exact fuel bits."""
        spec = resolve_spec(self.document,
                            "terrain",
                            configuration="restart_time")
        reference = self.root / "reference.nc"
        self._checkpoint(reference, spec, 12)
        self.assertTrue(check_checkpoint(reference, spec, 12)["pass"])
        for defect in ("fuel_bit", "perimeter", "clock", "class_zero",
                       "class_nan", "moisture_time", "uninitialized",
                       "init_time"):
            test = self.root / f"{defect}.nc"
            shutil.copy2(reference, test)
            with netCDF4.Dataset(test, "a") as dataset:
                if defect == "fuel_bit":
                    value = dataset["fuel_frac"][0, 0]
                    dataset["fuel_frac"][0, 0] = np.nextafter(value, np.inf)
                elif defect == "perimeter":
                    dataset.fire_perimeter_ignited = 0
                elif defect == "clock":
                    dataset.start_second = 4
                elif defect == "class_zero":
                    dataset["fmc_gc"][:] = 0
                elif defect == "class_nan":
                    dataset["fmc_gc"][:] = np.nan
                elif defect == "uninitialized":
                    dataset.fmc_initialized = 0
                elif defect == "init_time":
                    dataset.fmc_initialization_time = 0.0
                else:
                    dataset.fmc_fmoist_nexttime = 999.0
            self.assertFalse(
                compare_checkpoint(reference, test, spec)["pass"], defect)
            if defect != "fuel_bit":
                self.assertFalse(
                    check_checkpoint(test, spec, 12)["pass"], defect)
        self.assertFalse(
            compare_checkpoint(reference, self.root / "absent.nc",
                               spec)["pass"])

    def test_restart_chain_preserves_forcing_and_uses_previous_segment(
            self) -> None:
        """Exercise staging with a synthetic launcher and reject an extra output."""
        spec = resolve_spec(self.document,
                            "terrain",
                            configuration="restart_time")
        for extra in (False, True):
            root = self.root / str(extra)
            root.mkdir()
            (root / "wrf.nc").write_bytes(b"original full-duration forcing")
            for seconds in range(4, 61, 4):
                name = f"fire_restart_2020-01-01_00:{seconds // 60:02d}:{seconds % 60:02d}.nc"
                self._checkpoint(root / name, spec, seconds)
            for name in segment_names(spec, 0, 60):
                with netCDF4.Dataset(root / name, "w") as dataset:
                    dataset.createDimension("nx", 1)
                    dataset.createVariable("field", "f4", ("nx",))[:] = 1.0
            calls = []

            def launch(command: list, directory: Path, environment: dict,
                       timeout: int, driver: str) -> dict:
                """Emulate only file writes; no model process is launched."""
                begin, end = [(0, 4), (4, 12), (12, 28), (28, 60)][len(calls)]
                settings = json.loads((directory / "settings.json").read_text())
                self.assertEqual((directory / "wrf.nc").read_bytes(),
                                 (root / "wrf.nc").read_bytes())
                if calls:
                    self.assertEqual(
                        Path(settings["restart_source"]).parent, calls[-1])
                    self.assertIn("restart=.true.",
                                  (directory / "namelist.fire").read_text())
                for checkpoint in (False, True):
                    for name in segment_names(spec, begin, end, checkpoint):
                        shutil.copy2(root / name, directory / name)
                if extra:
                    (directory /
                     "fire_output_unexpected.nc").write_bytes(b"unexpected")
                calls.append(directory)
                return {"reasons": [], "exit_status": 0}

            # Loader rejection probes are exercised by model CTests, separately
            # from this synthetic segment-staging check.
            with patch("run_case.run_model", side_effect=launch), patch(
                    "restart.check_moisture_restart_loading", return_value=[]):
                result = run_restarts(spec, root, ["fixture"], {}, set())
            self.assertEqual(result["pass"], not extra, result["reasons"])
            self.assertEqual(len(calls), 4)
            self.assertEqual(len(result["comparisons"]), 21)

    #------------------------------------------------------------------------
    # Stored reference integrity and approval
    #------------------------------------------------------------------------

    def test_reference_corruption_is_rejected(self) -> None:
        """Require cryptographic integrity when reading stored reference data."""
        (self.root / "field.nc").write_bytes(b"changed")
        (self.root / "reference.json").write_text(
            json.dumps({"checksums": {
                "field.nc": "wrong"
            }}))
        with self.assertRaises(ValueError):
            verify_reference(self.root)

    def test_unapproved_reference_is_rejected(self) -> None:
        """An explicit directory does not replace recorded team approval."""
        (self.root / "reference.json").write_text(
            json.dumps({
                "checksums": {},
                "approval": "unapproved",
                "cases": {}
            }))
        with self.assertRaises(ValueError):
            compare_reference(self.root, {}, {})

    #------------------------------------------------------------------------
    # Incomplete model execution
    #------------------------------------------------------------------------

    def test_zero_exit_without_outputs_fails(self) -> None:
        """Catch Fortran STOP paths that return zero before producing results."""
        args = SimpleNamespace(config=MODULE_ROOT / "cases.yaml",
                               case="circle",
                               scale="small",
                               configuration="base",
                               execution="serial",
                               driver="standalone",
                               executable=Path(sys.executable),
                               run_root=self.root,
                               reference=None)
        # Temporarily substitute a process that reports success but writes no
        # model output. Nothing is launched, even though run_case is exercised.
        # The PBS marker permits this synthetic test on an HPC login node.
        environment = {
            "PBS_JOBID": "unit-fixture",
            "CFBM_RUN_ROOT": str(self.root / "build" / "runs")
        }
        successful_exit = SimpleNamespace(returncode=0)
        source = {"revision": "fixture", "changes": "local edits"}
        with (
                patch.dict(os.environ, environment),
                patch("run_case.subprocess.run", return_value=successful_exit),
                patch("run_case.source_identity", return_value=source),
                patch("run_case.SOURCE_ROOT", self.root),
        ):
            # The default build tree may hold results, but source directories
            # must still be rejected before creating any model files.
            result = run_case(args)
            with patch.dict(os.environ, {"CFBM_RUN_ROOT": str(self.root)}):
                with self.assertRaises(ValueError):
                    run_case(args)
        # Process success alone must never certify a completed integration.
        self.assertFalse(result["pass"])
        self.assertTrue(
            any("inventory" in reason for reason in result["reasons"]))


if __name__ == "__main__":
    unittest.main()
