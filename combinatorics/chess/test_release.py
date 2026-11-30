"""Exercise packaging boundaries using disposable synthetic inputs."""

from io import BytesIO
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch
import gzip
import json
import os
import subprocess
import tarfile
import unittest

import release
import verify_constraint_systems as constraints


class ReleaseTests(unittest.TestCase):
    def test_public_review_scope_is_explicit(self):
        document = (release.ROOT / release.CHESS / "REPRODUCTION.md").read_text()
        self.assertIn("public review branch", document)
        self.assertIn("Transition and Reachability Perturbations", document)
        self.assertIn("not a tagged release", document)
        self.assertIn("does not include Lean sources or certificates", document)
        self.assertNotIn("publication hold\nremains in effect", document)

    def setUp(self):
        self.temporary = TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        for source in set(release.INPUTS.values()):
            path = self.root / source
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(source.encode())
        self.refresh_pins()
        self.path = self.root / "supplement.tar.gz"

    def refresh_pins(self):
        pins = "".join(f"{release.digest((self.root / release.CHESS / name).read_bytes())}  {name}\n"
                       for name in release.SOURCE_NAMES if name != "SOURCES.sha256")
        (self.root / release.CHESS / "SOURCES.sha256").write_text(pins)

    def build(self):
        return release.build(self.path, root=self.root)

    def test_deterministic_allowlist(self):
        (self.root / "private.txt").write_text("excluded")
        first = self.build()
        self.assertEqual(first, self.build())
        manifest, data = release.inspect(self.path)
        self.assertEqual(set(data), set(release.INPUTS))
        self.assertFalse(manifest["formal_proofs_included"])
        self.assertFalse(manifest["public_release_authorized"])
        self.assertFalse(any(".git" in name or "riemann_zeta" in name
                             or name.endswith(".lean") for name in data))

    def test_missing_input_refused(self):
        (self.root / release.CHESS / "CountChessJointTest.hs").unlink()
        with self.assertRaises(ValueError):
            self.build()
        self.assertFalse(self.path.exists())

    def test_both_completion_models_supplied(self):
        self.build()
        _, data = release.inspect(self.path)
        for name in ("joint_constraint_counts.json", "gourion_square_colors16_14.txt",
                     "joint_square_color_counts.json"):
            with self.subTest(name=name):
                self.assertTrue(f"{release.CHESS}/publication/{name}" in data,
                                f"Missing count artifact: {name}")

    def test_license_selection_and_notice_payloads(self):
        self.build()
        manifest, data = release.inspect(self.path)
        self.assertEqual(manifest["original_code_license"], "GPL-3.0-only")
        self.assertFalse(manifest["public_release_authorized"])
        for name in (f"{release.CHESS}/COPYING", f"{release.CHESS}/LICENSING.md",
                     "combinatorics/licenses/ChessPositionRanking-MIT.txt"):
            with self.subTest(name=name):
                self.assertIn(name, data)
                self.assertEqual(data[name], (self.root / name).read_bytes())

    def test_missing_license_or_notice_refused(self):
        for name in (f"{release.CHESS}/COPYING", f"{release.CHESS}/LICENSING.md",
                     "combinatorics/licenses/ChessPositionRanking-MIT.txt"):
            with self.subTest(name=name):
                source = self.root / name
                contents = source.read_bytes()
                source.unlink()
                try:
                    with self.assertRaises(ValueError):
                        self.build()
                finally:
                    source.write_bytes(contents)

    def test_different_license_metadata_refused(self):
        for license_id in ("not_selected", "MIT", "GPL-3.0-or-later"):
            with self.subTest(license_id=license_id):
                self.build()
                with tarfile.open(self.path, "r:gz") as archive:
                    records = [(entry.name, archive.extractfile(entry).read())
                               for entry in archive.getmembers()]
                with tarfile.open(self.path, "w:gz") as archive:
                    for name, data in records:
                        if name == release.MANIFEST:
                            manifest = json.loads(data)
                            manifest["original_code_license"] = license_id
                            data = json.dumps(manifest).encode()
                        entry = tarfile.TarInfo(name)
                        entry.size = len(data)
                        archive.addfile(entry, BytesIO(data))
                with self.assertRaises(ValueError):
                    release.inspect(self.path)

    def test_stale_sources_refused(self):
        (self.root / release.CHESS / "CountChessJoint.hs").write_text("changed")
        with self.assertRaises(ValueError):
            self.build()

    def test_symlink_refused(self):
        path = self.root / release.CHESS / "CountChessJoint.hs"
        path.unlink()
        path.symlink_to(self.root / release.CHESS / "CountChessDirect.hs")
        with self.assertRaises(ValueError):
            self.build()

    def rewrite(self, extra=False):
        with tarfile.open(self.path, "r:gz") as archive:
            records = [(entry.name, archive.extractfile(entry).read()) for entry in archive.getmembers()]
        if extra:
            records.append(("../escaped", b"unwanted"))
        else:
            records = [(name, data + b"changed" if name == "README.md" else data) for name, data in records]
        with tarfile.open(self.path, "w:gz") as archive:
            for name, data in records:
                entry = tarfile.TarInfo(name)
                entry.size = len(data)
                archive.addfile(entry, BytesIO(data))

    def test_tampering_refused(self):
        self.build()
        self.rewrite()
        with self.assertRaises(ValueError):
            release.inspect(self.path)

    def test_unlisted_path_refused_before_extraction(self):
        self.build()
        self.rewrite(extra=True)
        with self.assertRaises(ValueError):
            release.inspect(self.path)

    def test_predictable_staging_symlink_is_not_followed(self):
        victim = self.root / "unrelated.txt"
        victim.write_bytes(b"preserve")
        staging = self.path.with_name(self.path.name + ".tmp")
        staging.symlink_to(victim)
        self.build()
        self.assertEqual(victim.read_bytes(), b"preserve")
        self.assertFalse(self.path.is_symlink())
        self.assertTrue(staging.is_symlink())
        release.inspect(self.path)

    def test_failed_validation_preserves_destination_and_cleans_staging(self):
        self.path.write_bytes(b"previous archive")
        before = set(self.root.iterdir())
        with patch.object(release, "inspect", side_effect=ValueError("invalid")):
            with self.assertRaises(ValueError):
                self.build()
        self.assertEqual(self.path.read_bytes(), b"previous archive")
        self.assertEqual(set(self.root.iterdir()), before)

    def test_output_symlink_is_replaced_without_touching_target(self):
        victim = self.root / "unrelated.txt"
        victim.write_bytes(b"preserve")
        self.path.symlink_to(victim)
        self.build()
        self.assertEqual(victim.read_bytes(), b"preserve")
        self.assertFalse(self.path.is_symlink())
        release.inspect(self.path)

    def test_trailing_bytes_and_extra_gzip_members_refused(self):
        self.build()
        original = self.path.read_bytes()
        for suffix in (b"unlisted payload", b"\0", gzip.compress(b"unlisted payload")):
            with self.subTest(suffix=suffix):
                self.path.write_bytes(original + suffix)
                with self.assertRaises(ValueError):
                    release.inspect(self.path)

    def test_trailing_payload_inside_gzip_refused(self):
        self.build()
        payload = gzip.decompress(self.path.read_bytes())
        self.path.write_bytes(gzip.compress(payload + b"unlisted payload"))
        with self.assertRaises(ValueError):
            release.inspect(self.path)

    def test_truncated_or_corrupt_gzip_refused(self):
        self.build()
        original = self.path.read_bytes()
        for payload in (original[:-1], original[:-8] + bytes(8)):
            with self.subTest(payload=payload[-8:]):
                self.path.write_bytes(payload)
                with self.assertRaises((ValueError, EOFError, OSError)):
                    release.inspect(self.path)

    def test_receipt_identifies_inspected_bytes(self):
        self.build()
        original = self.path.read_bytes()

        def replace_during_verification(*args, **kwargs):
            self.path.write_bytes(b"unverified replacement")
            return subprocess.CompletedProcess(args[0], 0)

        with patch.object(release.subprocess, "run", side_effect=replace_during_verification):
            receipt = release.verify(self.path)
        self.assertEqual(receipt["archive_sha256"], release.digest(original))

    def test_compressed_input_limit(self):
        self.build()
        size = self.path.stat().st_size
        with patch.object(release, "MAX_COMPRESSED_BYTES", size - 1, create=True):
            with self.assertRaisesRegex(ValueError, "compressed.*limit"):
                release.inspect(self.path)

    def test_decoded_limit_precedes_tar_parsing(self):
        self.build()
        payload = gzip.decompress(self.path.read_bytes())
        self.path.write_bytes(gzip.compress(payload + bytes(8192)))
        with patch.object(release, "MAX_DECOMPRESSED_BYTES", len(payload) + 4096, create=True):
            with patch.object(release.tarfile, "open", side_effect=AssertionError("parsed oversized tar")):
                with self.assertRaisesRegex(ValueError, "decompressed.*limit"):
                    release.inspect(self.path)

    def test_members_are_validated_without_unbounded_collection(self):
        self.build()
        with patch.object(tarfile.TarFile, "getmembers", side_effect=AssertionError("collected all members")):
            manifest, contents = release.inspect(self.path)
        self.assertEqual(set(contents), set(manifest["files"]))

    def fresh_table_recipe(self, target):
        tables = {"regenerate-capture": "gourion_symbolic16_14.txt",
                  "regenerate-square-colors": "gourion_square_colors16_14.txt"}
        if target not in tables:
            return "true"
        path = "publication/" + tables[target]
        return f"test ! -e {path} && printf %s {release.CHESS}/{path} > {path}"

    def test_make_environment_cannot_skip_recipes(self):
        marker = self.root / "executed"
        targets = ("regenerate-capture", "check-regenerated", "regenerate-square-colors", "check")
        makefile = ".PHONY: " + " ".join(targets) + "\n" + "".join(
            f"{target}:\n\t@{self.fresh_table_recipe(target)}\n\t@echo {target} >> '{marker}'\n"
            for target in targets)
        (self.root / release.CHESS / "Makefile").write_text(makefile)
        self.refresh_pins()
        self.build()
        for variable in ("MAKEFLAGS", "GNUMAKEFLAGS", "MFLAGS"):
            for flag in ("-n", "-t"):
                with self.subTest(variable=variable, flag=flag):
                    marker.unlink(missing_ok=True)
                    with patch.dict(os.environ, {variable: flag}):
                        result = release.verify(self.path, full=True, full_square_colors=True)
                    self.assertEqual(result["status"], "passed")
                    self.assertTrue(result["full_regeneration"])
                    self.assertTrue(result["square_color_regeneration"])
                    self.assertTrue(marker.exists(), "verification did not execute its recipes")
                    if marker.exists():
                        self.assertEqual(marker.read_text().splitlines(), list(targets))

    def test_square_color_regeneration_can_run_without_scalar_regeneration(self):
        target = "regenerate-square-colors"
        makefile = ("RTS := +RTS -M768m -RTS\nHALL_LIMIT := timeout 6900s prlimit --as=2147483648 --\n"
                    f".PHONY: {target} check\n{target}:\n"
                    "\t@test '$(RTS)' = '+RTS -M4g -RTS'\n"
                    "\t@test '$(HALL_LIMIT)' = 'timeout 14400s prlimit --as=12884901888 --'\n"
                    f"\t@{self.fresh_table_recipe(target)}\n"
                    "check:\n\t@test '$(RTS)' = '+RTS -M768m -RTS'\n")
        (self.root / release.CHESS / "Makefile").write_text(makefile)
        self.refresh_pins()
        self.build()
        result = release.verify(self.path, full_square_colors=True)
        self.assertFalse(result["full_regeneration"])
        self.assertTrue(result["square_color_regeneration"])
        self.assertFalse(release.verify(self.path)["square_color_regeneration"])

    def test_missing_or_changed_regenerated_table_fails_before_weighting(self):
        cases = (("regenerate-capture", "gourion_symbolic16_14.txt", {"full": True}),
                 ("regenerate-square-colors", "gourion_square_colors16_14.txt", {"full_square_colors": True}))
        for target, name, flags in cases:
            for recipe in ("true", f"echo changed > publication/{name}"):
                with self.subTest(target=target, recipe=recipe):
                    makefile = (f".PHONY: {target} check-regenerated check\n"
                                f"{target}:\n\t@{recipe}\n"
                                "check-regenerated check:\n\t@false\n")
                    (self.root / release.CHESS / "Makefile").write_text(makefile)
                    self.refresh_pins()
                    self.build()
                    with self.assertRaisesRegex(RuntimeError, name):
                        release.verify(self.path, **flags)

    def test_make_environment_cannot_ignore_failures(self):
        (self.root / release.CHESS / "Makefile").write_text(".PHONY: check\ncheck:\n\t@false\n")
        self.refresh_pins()
        self.build()
        with patch.dict(os.environ, {"MAKEFLAGS": "-i"}):
            with self.assertRaises(subprocess.CalledProcessError):
                release.verify(self.path)

    def test_python_override_cannot_skip_any_verification_stage(self):
        targets = ("regenerate-capture", "check-regenerated", "check")
        for full, failing in ((False, "check"), *((True, target) for target in targets)):
            with self.subTest(full=full, failing=failing):
                makefile = "PYTHON ?= python3\n.PHONY: " + " ".join(targets) + "\n"
                for target in targets:
                    command = ("$(PYTHON) -c 'raise SystemExit(73)'" if target == failing
                               else self.fresh_table_recipe(target))
                    makefile += f"{target}:\n\t@{command}\n"
                (self.root / release.CHESS / "Makefile").write_text(makefile)
                self.refresh_pins()
                self.build()
                with patch.dict(os.environ, {"PYTHON": "true"}):
                    with self.assertRaises(subprocess.CalledProcessError):
                        release.verify(self.path, full=full)


class OriginTableTests(unittest.TestCase):
    def setUp(self):
        self.temporary = TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.data = Path(self.temporary.name)
        self.tables = self.data / "mcdonagh_exclusion_tables"
        self.tables.mkdir()
        self.data_patch = patch.object(constraints, "DATA", self.data)
        self.data_patch.start()
        self.addCleanup(self.data_patch.stop)

    def record(self, board=8, limit=8, branch="Ordinary", exclusion="WhiteFailure",
               entries="[((3,0,0),2)]"):
        pin = constraints.PINS["CountChessPawnExclusions.hs"]
        return (f'TableRecord {{recordSource = "{pin}  CountChessPawnExclusions.hs\\n", '
                f'recordBoard = {board}, recordLimit = {limit}, recordBranch = {branch}, '
                f'recordExclusion = {exclusion}, recordSeconds = 0.25, '
                f'recordTable = fromList {entries}}}\n')

    def test_valid_table_identities(self):
        for branch, encoded in (("ordinary", "Ordinary"), ("target-0", "Target 0")):
            (self.tables / f"{branch}-WhiteFailure.txt").write_text(self.record(branch=encoded))
            self.assertEqual(constraints.read_origin_table(branch, "WhiteFailure"), {(3, 0, 0): 2})

    def test_mismatched_table_identity_refused(self):
        for changes in ({"board": 6}, {"limit": 7}, {"branch": "Target 0"},
                        {"exclusion": "BlackFailure"}):
            with self.subTest(changes=changes):
                (self.tables / "ordinary-WhiteFailure.txt").write_text(self.record(**changes))
                with self.assertRaises(AssertionError):
                    constraints.read_origin_table("ordinary", "WhiteFailure")

    def test_swapped_failure_tables_refused_before_inclusion_exclusion(self):
        for filename, encoded in (("WhiteFailure", "BlackFailure"),
                                  ("BlackFailure", "WhiteFailure")):
            (self.tables / f"ordinary-{filename}.txt").write_text(self.record(exclusion=encoded))
            with self.assertRaises(AssertionError):
                    constraints.read_origin_table("ordinary", filename)

    def test_invalid_coordinate_domains_and_types_refused(self):
        keys = ((-1, 0, 0), (9, 0, 0), (0, -1, 0), (0, 9, 0),
                (1, 1, -1), (1, 1, 2), (1, 1), (1, 1, 0, 0),
                (True, 1, 0), (1.0, 1, 0), "abc", None, [1, 1, 0])
        for key in keys:
            with self.subTest(key=key):
                (self.tables / "ordinary-WhiteFailure.txt").write_text(
                    self.record(entries=repr([(key, 1)])))
                with self.assertRaises(AssertionError):
                    constraints.read_origin_table("ordinary", "WhiteFailure")

    def test_malformed_rows_and_counts_refused(self):
        for entries in ("[True]", "[(1,2,3)]", "[([1,1,0],1)]",
                        "[((1,1,0),True)]", "[((1,1,0),1.0)]",
                        "[((1,1,0),-1)]", "[((1,1,0),'1')]",
                        "[((1,1,0),1),((1,1,0),2)]"):
            with self.subTest(entries=entries):
                (self.tables / "ordinary-WhiteFailure.txt").write_text(self.record(entries=entries))
                with self.assertRaises(AssertionError):
                    constraints.read_origin_table("ordinary", "WhiteFailure")

    def test_boundary_coordinates_and_empty_table_accepted(self):
        for rows in ([], [((0, 0, 0), 1), ((8, 0, 0), 2), ((0, 8, 0), 3),
                         ((8, 8, 8), 4), ((8, 7, 7), 0)]):
            with self.subTest(rows=rows):
                (self.tables / "ordinary-WhiteFailure.txt").write_text(self.record(entries=repr(rows)))
                self.assertEqual(constraints.read_origin_table("ordinary", "WhiteFailure"), dict(rows))


class ProvenanceTests(unittest.TestCase):
    def test_historical_claim_does_not_become_verified_source(self):
        recorded = {"old.hs": "a" * 64, "same.hs": "b" * 64, "missing.hs": "c" * 64}
        current = {"old.hs": "d" * 64, "same.hs": "b" * 64}
        with patch.object(constraints, "RECORDED_PRODUCER_PINS", recorded, create=True):
            report = constraints.source_provenance(current)
        self.assertEqual(report["verified_current_sources"], current)
        self.assertFalse(report["historical_execution_verified"])
        claims = report["recorded_producer_claims"]
        self.assertEqual(claims["old.hs"]["recorded_sha256"], "a" * 64)
        self.assertEqual(claims["old.hs"]["included_sha256"], "d" * 64)
        self.assertFalse(claims["old.hs"]["source_bytes_match"])
        self.assertTrue(claims["same.hs"]["source_bytes_match"])
        self.assertIsNone(claims["missing.hs"]["included_sha256"])
        self.assertFalse(claims["missing.hs"]["source_bytes_match"])


class InventoryWeightTests(unittest.TestCase):
    def test_visible_inventories_and_rights(self):
        self.assertEqual(constraints.inventory_orders(8, 0)[(1, 0)], 1)
        self.assertEqual(constraints.inventory_orders(8, 0)[(2, 0)], 8)
        for rights, free, orders in ((0, 8, 5040), (1, 6, 180), (2, 5, 30)):
            self.assertEqual(constraints.inventory_orders(8, rights)[(free, 0)], orders)
        for pawns in range(9):
            for rights in range(3):
                inventory = constraints.inventory_orders(pawns, rights)
                self.assertEqual({rho for _, rho in inventory}, set(range(9-pawns)))
                self.assertTrue(all(free + rights + int(rights > 0) + pawns <= 16
                                    for free, _ in inventory))

    def test_budget_boundaries(self):
        threshold = constraints.opposition_threshold
        self.assertEqual(threshold(8, 8, 8, 8, 0, 0, 0, 0), 8)
        self.assertEqual(threshold(8, 8, 7, 8, 0, 0, 0, 0), 7)
        self.assertEqual(threshold(0, 0, 12, 12, 8, 8, 0, 0), 0)
        self.assertIsNone(threshold(0, 0, 13, 13, 8, 8, 0, 0))
        self.assertIsNone(threshold(8, 8, 8, 8, 1, 0, 0, 0))

    def test_sixteen_pawn_weights_match_original_inventory_enumeration(self):
        for reserved in (0, 2):
            weights = constraints.general_weights(8, 8, reserved)
            for opposed in range(9):
                expected = tuple(sum(constraints.weights(i, j, reserved)[column]
                                     for i in range(1, 9) for j in range(1, 9)
                                     if i+j <= 8+opposed) for column in (0, 1))
                self.assertEqual(weights[opposed], expected)


if __name__ == "__main__":
    unittest.main()
