package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}

final class DbpfTargetedIndexer(parallelism: Int = DbpfTargetedIndexer.defaultParallelism):
  def index(
      files: Vector[PluginFile],
      includeDisabled: Boolean,
      targetTgis: Set[TgiKey]
  ): DbpfPackageIndexResult =
    if targetTgis.isEmpty then DbpfPackageIndexResult(Vector.empty, Vector.empty)
    else
      val candidates =
        files
          .filter(file => dbpfLikeKinds.contains(file.kind))
          .filter(file => includeDisabled || file.state == PluginFileState.Enabled)

      val results =
        if parallelism <= 1 || candidates.size <= 1 then indexSequential(candidates, targetTgis)
        else indexParallel(candidates, targetTgis)

      val packages = Vector.newBuilder[DbpfPackageIndex]
      val diagnostics = Vector.newBuilder[ScanDiagnostic]
      results.foreach {
        case Right(Some(index)) => packages += index
        case Right(None)        => ()
        case Left(diagnostic)   => diagnostics += diagnostic
      }

      DbpfPackageIndexResult(packages.result(), diagnostics.result())

  private def indexSequential(
      files: Vector[PluginFile],
      targetTgis: Set[TgiKey]
  ): Vector[Either[ScanDiagnostic, Option[DbpfPackageIndex]]] =
    files.map(indexOne(_, targetTgis))

  private def indexParallel(
      files: Vector[PluginFile],
      targetTgis: Set[TgiKey]
  ): Vector[Either[ScanDiagnostic, Option[DbpfPackageIndex]]] =
    ParallelTasks.mapOrdered(files, parallelism)(indexOne(_, targetTgis))

  private def indexOne(
      file: PluginFile,
      targetTgis: Set[TgiKey]
  ): Either[ScanDiagnostic, Option[DbpfPackageIndex]] =
    DbpfIndexReader.readIndex(file.path) match
      case Right(index) =>
        val entries = index.entries.filter(entry => targetTgis.contains(entry.tgi))
        Right(Option.when(entries.nonEmpty)(DbpfPackageIndex(file, DbpfIndex(entries))))
      case Left(diagnostic) =>
        Left(diagnostic)

  private val dbpfLikeKinds: Set[PluginFileKind] =
    Set(PluginFileKind.Dat, PluginFileKind.Sc4Lot, PluginFileKind.Sc4Desc, PluginFileKind.Sc4Model)

object DbpfTargetedIndexer:
  val defaultParallelism: Int =
    Parallelism.defaultDbpfParallelism
