package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import java.nio.file.Path

class DiagnosticScanInputsSuite extends munit.FunSuite:
  private val config = AppConfig.Default.copy(
    pluginsFolder = Path.of("/synthetic/profile/Plugins"),
    canonicalTreeSourceFolder = Some(Path.of("/synthetic/canonical tree"))
  )

  test("option-only plugin scan uses configured root rather than treating flag as path") {
    assertEquals(DiagnosticScanInputs.pluginsRoot(Vector("--no-disabled"), config, Set("--no-disabled")), config.pluginsFolder)
  }

  test("explicit scan root preserves spaces and overrides configuration") {
    val root = Path.of("/synthetic/copied Plugins")
    assertEquals(DiagnosticScanInputs.pluginsRoot(Vector("--no-disabled", root.toString), config, Set("--no-disabled")), root)
    assertEquals(DiagnosticScanInputs.canonicalRoot(Vector(root.toString), config), root)
  }

  test("unknown flags and multiple path arguments are rejected before scanning") {
    intercept[IllegalArgumentException](DiagnosticScanInputs.pluginsRoot(Vector("--unknown"), config))
    intercept[IllegalArgumentException](DiagnosticScanInputs.pluginsRoot(Vector(""), config))
    intercept[IllegalArgumentException](DiagnosticScanInputs.pluginsRoot(Vector("one", "two"), config))
    intercept[IllegalArgumentException](DiagnosticScanInputs.canonicalRoot(Vector("--no-disabled"), config))
  }

  test("canonical scan uses configured source and requires input when unavailable") {
    assertEquals(DiagnosticScanInputs.canonicalRoot(Vector.empty, config), config.canonicalTreeSourceFolder.get)
    val error = intercept[IllegalArgumentException] {
      DiagnosticScanInputs.canonicalRoot(Vector.empty, config.copy(canonicalTreeSourceFolder = None))
    }
    assert(error.getMessage.contains("canonical source folder"))
  }
