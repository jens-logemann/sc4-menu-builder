package ch.jevans.sc4menu.managed

import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.{Files, LinkOption, NoSuchFileException, Path, StandardOpenOption}
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.security.MessageDigest

/** Bounded streaming fingerprint; no symlink following or whole-DAT buffering. */
private[managed] final case class ManagedMigrationFileIdentity(key: Option[AnyRef], size: Long,
    modified: FileTime, digest: Vector[Byte]):
  def owns(current: ManagedMigrationFileIdentity): Boolean =
    key.nonEmpty && key == current.key && size == current.size && modified == current.modified && digest == current.digest

private[managed] object ManagedMigrationFileIdentity:
  def exists(path: Path): Boolean = existsWith(path, attributes)
  private[managed] def existsWith(path: Path, probe: Path => BasicFileAttributes): Boolean =
    try
      probe(path)
      true
    catch case _: NoSuchFileException => false
  def attributes(path: Path): BasicFileAttributes =
    Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
  def read(path: Path): ManagedMigrationFileIdentity =
    val before = attributes(path)
    require(before.isRegularFile, s"Migration input is not a regular file: $path")
    val hash = MessageDigest.getInstance("SHA-256")
    val channel = FileChannel.open(path, StandardOpenOption.READ, LinkOption.NOFOLLOW_LINKS)
    try
      val buffer = ByteBuffer.allocate(64 * 1024)
      var count = channel.read(buffer)
      while count >= 0 do
        buffer.flip()
        hash.update(buffer)
        buffer.clear()
        count = channel.read(buffer)
    finally channel.close()
    val after = attributes(path)
    require(before.fileKey() == after.fileKey() && before.size() == after.size() &&
      before.lastModifiedTime() == after.lastModifiedTime(), s"Migration input changed while reading: $path")
    ManagedMigrationFileIdentity(Option(after.fileKey()), after.size(), after.lastModifiedTime(), hash.digest().toVector)
