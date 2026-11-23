package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.ResourceKind
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}

final case class DbpfPackageIndex(file: PluginFile, index: DbpfIndex):
  def entryCount: Int = index.entries.size
  def count(kind: ResourceKind): Int = index.count(kind)
  def hasKind(kind: ResourceKind): Boolean = index.hasKind(kind)

final case class DbpfPackageIndexResult(
    packages: Vector[DbpfPackageIndex],
    diagnostics: Vector[ScanDiagnostic]
):
  def entryCount: Int = packages.map(_.entryCount).sum
  def count(kind: ResourceKind): Int = packages.map(_.count(kind)).sum

final class DbpfPackageIndexer(parallelism: Int = DbpfPackageIndexer.defaultParallelism):
  def index(files: Vector[PluginFile], includeDisabled: Boolean): DbpfPackageIndexResult =
    val candidates =
      files
        .filter(file => dbpfLikeKinds.contains(file.kind))
        .filter(file => includeDisabled || file.state == PluginFileState.Enabled)

    val results =
      if parallelism <= 1 || candidates.size <= 1 then indexSequential(candidates)
      else indexParallel(candidates)

    val packages = Vector.newBuilder[DbpfPackageIndex]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]

    results.foreach {
      case Right(index)      => packages += index
      case Left(diagnostic)  => diagnostics += diagnostic
    }

    DbpfPackageIndexResult(packages.result(), diagnostics.result())

  private def indexSequential(files: Vector[PluginFile]): Vector[Either[ScanDiagnostic, DbpfPackageIndex]] =
    files.map(indexOne)

  private def indexParallel(files: Vector[PluginFile]): Vector[Either[ScanDiagnostic, DbpfPackageIndex]] =
    ParallelTasks.mapOrdered(files, parallelism)(indexOne)

  private def indexOne(file: PluginFile): Either[ScanDiagnostic, DbpfPackageIndex] =
    DbpfIndexReader.readIndex(file.path) match
      case Right(index)     => Right(DbpfPackageIndex(file, index))
      case Left(diagnostic) => Left(diagnostic)

  private val dbpfLikeKinds: Set[PluginFileKind] =
    Set(PluginFileKind.Dat, PluginFileKind.Sc4Lot, PluginFileKind.Sc4Desc, PluginFileKind.Sc4Model)

object DbpfPackageIndexer:
  val defaultParallelism: Int =
    Parallelism.defaultDbpfParallelism
