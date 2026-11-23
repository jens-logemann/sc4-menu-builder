package ch.jevans.sc4menu.ui

import java.nio.file.Path
import ch.jevans.sc4menu.model.TgiKey

class PatchTargetScanOptionsSuite extends munit.FunSuite:
  test("absence of explicit root leaves configured output selection to caller") {
    assertEquals(PatchTargetScanOptions.parse(Vector.empty).patchRoot, None)
  }

  test("quoted positional and named roots preserve spaces") {
    val root = Path.of("/synthetic/patch output")
    assertEquals(PatchTargetScanOptions.parse(Vector(root.toString)).patchRoot, Some(root))
    assertEquals(PatchTargetScanOptions.parse(Vector(s"--patch-root=$root", "--progress")).patchRoot, Some(root))
  }

  test("invalid numeric, target, unknown and ambiguous path arguments fail explicitly") {
    Vector(
      Vector("--parallelism=0"), Vector("--parallelism=invalid"), Vector("--target=invalid"),
      Vector("--unknown"), Vector("one", "two"), Vector("--patch-root=one", "two"),
      Vector("--patch-root="), Vector("--patch-root=one", "--patch-root=two")
    ).foreach(args => intercept[IllegalArgumentException](PatchTargetScanOptions.parse(args)))
  }

  test("valid options collect target identities without changing path boundaries") {
    val first = TgiKey(TgiKey.ExemplarType, 1, 2)
    val second = TgiKey(TgiKey.ExemplarType, 1, 3)
    val options = PatchTargetScanOptions.parse(Vector(
      s"--target=${first.display}", s"--target=${second.display}", "--parallelism=2", "--rebuild-cache", "--progress"
    ))
    assertEquals(options.targets, Set(first, second))
    assertEquals(options.parallelism, 2)
    assert(options.rebuildCache && options.progress)
  }
