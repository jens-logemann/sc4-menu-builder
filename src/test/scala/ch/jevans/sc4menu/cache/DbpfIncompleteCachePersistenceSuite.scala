package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.{ButtonTextResourcePayload, ButtonIconResourcePayload}
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}
import java.nio.file.{Files, Path}

class DbpfIncompleteCachePersistenceSuite extends munit.FunSuite:
  test("partial reads cannot overwrite complete button, startup or metadata bundle records") {
    val root = Files.createTempDirectory("sc4-incomplete-cache-gates")
    try
      val button = ButtonResourceCache(root.resolve("buttons.bin"))
      val startup = StartupMenuGraphCache(root.resolve("startup.bin"))
      val bundle = PluginMenuMetadataBundleCache(root.resolve("bundle.bin"))
      def saves(diagnostics: Vector[ScanDiagnostic]): Vector[Either[String, Boolean]] =
        val payload = ButtonResourceCachePayload(ButtonTextResourcePayload(Map.empty, diagnostics),
          ButtonIconResourcePayload(Vector.empty, Vector.empty))
        Vector(button.save(Vector.empty, Vector.empty, payload),
          startup.save(Vector.empty, false, 0, Vector.empty, payload, diagnostics),
          bundle.save(Vector.empty, false, DbpfPackageIndexResult(Vector.empty, Vector.empty), TgiIndex.Empty, Vector.empty, diagnostics))
      assertEquals(saves(Vector.empty), Vector.fill(3)(Right(true)))
      val paths = Vector(button.cachePath, startup.cachePath, bundle.cachePath)
      val before = paths.map(path => Files.readAllBytes(path).toVector)
      for code <- Vector(DiagnosticCode.DbpfReadFailed, DiagnosticCode.DbpfDecodeFailed) do
        val failed = Vector(ScanDiagnostic(Some(root.resolve("input.dat")), DiagnosticSeverity.Warning, "incomplete", code))
        assertEquals(saves(failed), Vector.fill(3)(Right(false)))
        assertEquals(paths.map(path => Files.readAllBytes(path).toVector), before)
      assertEquals(saves(Vector(ScanDiagnostic(None, DiagnosticSeverity.Warning, "ordinary domain warning"))), Vector.fill(3)(Right(true)))
    finally ShardedCacheStore.deleteTree(root)
  }

  test("partial save skips filesystem admission and does not report a write error") {
    val root = Files.createTempDirectory("sc4-incomplete-cache-no-io")
    try
      val blocker = root.resolve("regular-file")
      Files.write(blocker, Array[Byte](1))
      val warning = Vector(ScanDiagnostic(None, DiagnosticSeverity.Warning, "unreadable resource", DiagnosticCode.DbpfDecodeFailed))
      val payload = ButtonResourceCachePayload(ButtonTextResourcePayload(Map.empty, warning), ButtonIconResourcePayload(Vector.empty, Vector.empty))
      assertEquals(ButtonResourceCache(blocker.resolve("cache.bin")).save(Vector.empty, Vector.empty, payload), Right(false))
      assertEquals(Files.readAllBytes(blocker).toVector, Vector[Byte](1))
    finally ShardedCacheStore.deleteTree(root)
  }
