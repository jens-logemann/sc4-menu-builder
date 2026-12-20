#!/usr/bin/env python3
"""Exercise production ZIP packaging/verification with an assembled JAR in a disposable fixture.

Only sbt compilation is stubbed (the input is an actual assembly). All fixture files
are ignored in its empty Git repository so the production clean-worktree guard can
run without creating a commit. Nothing is uploaded or written to the real dist folder.
"""

import io
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile

REPO = Path(__file__).resolve().parents[2]
METADATA = REPO / "src/main/resources/ch/jevans/sc4menu/app.properties"
VERSION = next(line.split("=", 1)[1] for line in METADATA.read_text().splitlines() if line.startswith("app.version="))
JAR = Path(sys.argv.pop(1)).resolve() if len(sys.argv) > 1 else REPO / f"dist/sc4-menu-builder-{VERSION}.jar"


def replace_entry(data, name, replacement):
    output = io.BytesIO()
    with zipfile.ZipFile(io.BytesIO(data)) as source, zipfile.ZipFile(output, "w", zipfile.ZIP_DEFLATED) as target:
        for entry in source.infolist():
            if entry.filename == name:
                if replacement is not None:
                    target.writestr(entry, replacement)
            else:
                target.writestr(entry, source.read(entry))
    return output.getvalue()


class PackagingTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temp = tempfile.TemporaryDirectory(prefix="sc4 notices packaging ")
        cls.root = Path(cls.temp.name)
        for name in ["tools/build-fat-jar", "tools/verify-release-zip", "tools/verify-third-party-notices",
                     "README.md", "LICENSE", "INSTALLATION.md", "RELEASE_NOTES.md", "THIRD_PARTY_NOTICES.md",
                     "src/main/resources/ch/jevans/sc4menu/app.properties", "packaging/icons/png/sc4-menu-builder-512.png"]:
            target = cls.root / name
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(REPO / name, target)
        shutil.copytree(REPO / "licenses", cls.root / "licenses")
        shutil.copy2(JAR, cls.root / "input.jar")
        wrapper = cls.root / "tools/sbt"
        wrapper.write_text(f'#!/bin/bash\nset -eu\nmkdir -p dist\ncp input.jar dist/sc4-menu-builder-{VERSION}.jar\n')
        wrapper.chmod(0o755)
        subprocess.run(["git", "init", "--quiet", str(cls.root)], check=True)
        (cls.root / ".git/info/exclude").write_text("*\n")
        env = dict(os.environ, SC4_MENU_BUILDER_SKIP_TESTS="1", SC4_MENU_BUILDER_CREATE_ZIP="1")
        env.pop("SC4_MENU_BUILDER_ZIP_OUTPUT_DIR", None)
        result = subprocess.run(["./tools/build-fat-jar"], cwd=cls.root, env=env,
                                capture_output=True, text=True, timeout=60)
        if result.returncode:
            raise AssertionError(result.stdout + result.stderr)
        cls.archive = (cls.root / f"dist/sc4-menu-builder-{VERSION}.zip").read_bytes()

    @classmethod
    def tearDownClass(cls):
        cls.temp.cleanup()

    def verify(self, data):
        archive = self.root / "candidate.zip"
        archive.write_bytes(data)
        return subprocess.run(["./tools/verify-release-zip", str(archive)], cwd=self.root,
                              capture_output=True, text=True, timeout=30)

    def test_production_builder_preserves_all_notices(self):
        result = self.verify(self.archive)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        with zipfile.ZipFile(io.BytesIO(self.archive)) as archive:
            for source in [REPO / "LICENSE", REPO / "THIRD_PARTY_NOTICES.md", *(REPO / "licenses/third-party").iterdir()]:
                self.assertEqual(archive.read("SC4 Menu Builder/" + str(source.relative_to(REPO))), source.read_bytes())

    def test_unapproved_class_package_is_rejected(self):
        self.assert_unapproved_class_rejected("unexpected/component/Injected.class")

    def test_unapproved_multi_release_class_package_is_rejected(self):
        self.assert_unapproved_class_rejected("META-INF/versions/9/unexpected/component/Injected.class")

    def assert_unapproved_class_rejected(self, name):
        with zipfile.ZipFile(io.BytesIO(self.archive)) as archive:
            jar = archive.read("SC4 Menu Builder/sc4-menu-builder.jar")
        output = io.BytesIO()
        with zipfile.ZipFile(io.BytesIO(jar)) as source, zipfile.ZipFile(output, "w", zipfile.ZIP_DEFLATED) as target:
            for entry in source.infolist():
                target.writestr(entry, source.read(entry))
            target.writestr(name, b"synthetic unapproved class")
        data = replace_entry(self.archive, "SC4 Menu Builder/sc4-menu-builder.jar", output.getvalue())
        result = self.verify(data)
        self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("unapproved class package", result.stderr)

    def test_unapproved_embedded_notice_is_rejected(self):
        with zipfile.ZipFile(io.BytesIO(self.archive)) as archive:
            jar = archive.read("SC4 Menu Builder/sc4-menu-builder.jar")
        output = io.BytesIO()
        with zipfile.ZipFile(io.BytesIO(jar)) as source, zipfile.ZipFile(output, "w", zipfile.ZIP_DEFLATED) as target:
            for entry in source.infolist():
                target.writestr(entry, source.read(entry))
            target.writestr("META-INF/sc4-menu-builder/licenses/third-party/unapproved-evidence.txt", b"synthetic extra")
        data = replace_entry(self.archive, "SC4 Menu Builder/sc4-menu-builder.jar", output.getvalue())
        result = self.verify(data)
        self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("notice payload", result.stderr)

    def test_missing_project_license_is_rejected(self):
        data = replace_entry(self.archive, "SC4 Menu Builder/LICENSE", None)
        self.assertNotEqual(self.verify(data).returncode, 0)

    def test_changed_embedded_project_license_is_rejected(self):
        with zipfile.ZipFile(io.BytesIO(self.archive)) as archive:
            jar = archive.read("SC4 Menu Builder/sc4-menu-builder.jar")
        jar = replace_entry(jar, "META-INF/sc4-menu-builder/LICENSE", b"changed")
        data = replace_entry(self.archive, "SC4 Menu Builder/sc4-menu-builder.jar", jar)
        self.assertNotEqual(self.verify(data).returncode, 0)

    def test_missing_external_notice_is_rejected(self):
        data = replace_entry(self.archive, "SC4 Menu Builder/THIRD_PARTY_NOTICES.md", None)
        self.assertNotEqual(self.verify(data).returncode, 0)

    def test_changed_external_license_is_rejected(self):
        data = replace_entry(self.archive, "SC4 Menu Builder/licenses/third-party/scdbpf-MIT.txt", b"changed")
        self.assertNotEqual(self.verify(data).returncode, 0)

    def test_missing_embedded_license_is_rejected(self):
        with zipfile.ZipFile(io.BytesIO(self.archive)) as archive:
            jar = archive.read("SC4 Menu Builder/sc4-menu-builder.jar")
        jar = replace_entry(jar, "META-INF/sc4-menu-builder/licenses/third-party/pureimage-MIT.txt", None)
        data = replace_entry(self.archive, "SC4 Menu Builder/sc4-menu-builder.jar", jar)
        self.assertNotEqual(self.verify(data).returncode, 0)

    def test_changed_embedded_notice_is_rejected(self):
        with zipfile.ZipFile(io.BytesIO(self.archive)) as archive:
            jar = archive.read("SC4 Menu Builder/sc4-menu-builder.jar")
        jar = replace_entry(jar, "META-INF/sc4-menu-builder/THIRD_PARTY_NOTICES.md", b"changed")
        data = replace_entry(self.archive, "SC4 Menu Builder/sc4-menu-builder.jar", jar)
        self.assertNotEqual(self.verify(data).returncode, 0)

    def test_symlinked_output_is_not_deleted(self):
        output = self.root / "dist/licenses"
        saved = self.root / "saved-licenses"
        external = self.root / "external"
        external.mkdir()
        marker = external / "keep.txt"
        marker.write_text("preserve")
        output.rename(saved)
        try:
            output.symlink_to(external, target_is_directory=True)
            result = subprocess.run(["./tools/build-fat-jar"], cwd=self.root,
                                    env=dict(os.environ, SC4_MENU_BUILDER_SKIP_TESTS="1", SC4_MENU_BUILDER_CREATE_ZIP="0"),
                                    capture_output=True, text=True, timeout=30)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Refusing to replace a symlinked", result.stderr)
            self.assertEqual(marker.read_text(), "preserve")
        finally:
            output.unlink()
            saved.rename(output)

    def test_missing_source_inventory_is_rejected(self):
        source = self.root / "licenses/third-party"
        saved = self.root / "saved-inventory"
        source.rename(saved)
        try:
            result = subprocess.run(["./tools/verify-third-party-notices", "input.jar"], cwd=self.root,
                                    capture_output=True, text=True, timeout=15)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Missing project license, third-party notice sources", result.stderr)
        finally:
            saved.rename(source)


if __name__ == "__main__":
    unittest.main()
