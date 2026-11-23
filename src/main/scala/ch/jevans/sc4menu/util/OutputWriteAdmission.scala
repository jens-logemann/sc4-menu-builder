package ch.jevans.sc4menu.util

import java.nio.file.Path
import scala.collection.mutable

/** Process-local admission only; registry synchronization never surrounds filesystem IO. */
private[sc4menu] final class OutputWriteAdmission:
  private val lock = Object()
  private val writers = mutable.HashMap.empty[Path, Int]
  private val migrations = mutable.HashSet.empty[MigrationLease]
  private def normalized(path: Path): Path = path.toAbsolutePath.normalize()
  private def overlaps(a: Path, b: Path): Boolean = a.startsWith(b) || b.startsWith(a)

  def reserveWrite(path: Path, permit: Option[StagedWritePermit] = None): Either[String, WriteLease] = lock.synchronized {
    val key = normalized(path)
    val conflicts = migrations.filter(_.roots.exists(overlaps(key, _)))
    val admitted = permit match
      case None => conflicts.isEmpty
      case Some(value) =>
        !value.used && value.path == key && migrations.contains(value.owner) && conflicts == Set(value.owner)
    if !admitted then Left(s"Output write is blocked by a managed folder migration: $path")
    else
      permit.foreach(_.used = true)
      writers.update(key, writers.getOrElse(key, 0) + 1)
      Right(new WriteLease(key))
  }

  def reserveMigration(roots: Vector[Path]): Either[String, MigrationLease] = lock.synchronized {
    val keys = roots.map(normalized).distinct
    require(keys.nonEmpty, "Migration admission needs at least one root")
    if writers.keysIterator.exists(path => keys.exists(overlaps(path, _))) ||
        migrations.exists(lease => lease.roots.exists(a => keys.exists(overlaps(a, _)))) then
      Left("Managed folder migration is blocked by an active output write or migration; retry after it completes")
    else
      val lease = new MigrationLease(keys)
      migrations += lease
      Right(lease)
  }

  private[sc4menu] def activeCount: Int = lock.synchronized(writers.values.sum + migrations.size)

  final class WriteLease private[OutputWriteAdmission] (key: Path) extends AutoCloseable:
    private var closed = false
    override def close(): Unit = lock.synchronized {
      if !closed then
        closed = true
        val remaining = writers(key) - 1
        if remaining == 0 then writers.remove(key) else writers.update(key, remaining)
    }

  final class StagedWritePermit private[OutputWriteAdmission] (
      private[OutputWriteAdmission] val owner: MigrationLease,
      private[OutputWriteAdmission] val path: Path):
    private[OutputWriteAdmission] var used = false

  final class MigrationLease private[OutputWriteAdmission] (
      private[OutputWriteAdmission] val roots: Vector[Path]) extends AutoCloseable:
    def ownsRoots(paths: Vector[Path]): Boolean = lock.synchronized {
      migrations.contains(this) && roots.toSet == paths.map(normalized).toSet
    }
    def permitStagedWrite(path: Path): StagedWritePermit = lock.synchronized {
      val key = normalized(path)
      require(migrations.contains(this) && roots.exists(root => key.startsWith(root) && key != root),
        "Staged write permit requires its active migration root")
      new StagedWritePermit(this, key)
    }
    override def close(): Unit = lock.synchronized { migrations -= this; () }

private[sc4menu] object OutputWriteAdmission:
  val shared = new OutputWriteAdmission
