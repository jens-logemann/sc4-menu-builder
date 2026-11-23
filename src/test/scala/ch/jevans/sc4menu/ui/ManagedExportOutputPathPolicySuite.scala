package ch.jevans.sc4menu.ui

import java.nio.file.Path

class ManagedExportOutputPathPolicySuite extends munit.FunSuite:
  test("accepts only direct files in the configured output folder") {
    val folder = Path.of("/plugins/zz-sc4-menu-builder")

    assert(ManagedExportOutputPathPolicy.accepts(folder, folder.resolve("managed.dat")))
    assert(!ManagedExportOutputPathPolicy.accepts(folder, folder.resolve("nested/managed.dat")))
    assert(!ManagedExportOutputPathPolicy.accepts(folder, Path.of("/downloads/managed.dat")))
  }
