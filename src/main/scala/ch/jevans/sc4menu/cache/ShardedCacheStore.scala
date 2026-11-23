package ch.jevans.sc4menu.cache

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream}
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantReadWriteLock
import scala.collection.mutable
import scala.util.control.NonFatal

private[sc4menu] trait ShardedCacheCodec[A]:
  def read(input: DataInputStream): A
  def write(output: DataOutputStream, record: A): Unit

private[sc4menu] enum ShardedCacheLoadMode:
  case Eager, Lazy

private[sc4menu] final case class ShardedCacheSession[A](
    root: Path,
    layerMagic: String,
    version: Int,
    codec: ShardedCacheCodec[A],
    shardPrefixLength: Int,
    generation: Long,
    shards: mutable.Map[String, mutable.Map[String, A]],
    corruptShards: mutable.Set[String],
    loadedShards: mutable.Set[String],
    dirtyShards: mutable.Set[String]
):
  def get(key: String): Option[A] = synchronized {
    ShardedCacheStore.withCurrentGeneration(root, generation) {
      val id = ShardedCacheStore.shardId(key, shardPrefixLength)
      ensureShardLoaded(id)
      shards.get(id).flatMap(_.get(key))
    }.flatten
  }

  def put(key: String, record: A): Unit = synchronized {
    ShardedCacheStore.withCurrentGeneration(root, generation) {
      val id = ShardedCacheStore.shardId(key, shardPrefixLength)
      ensureShardLoaded(id)
      val records = shards.getOrElseUpdate(id, mutable.Map.empty)
      records.update(key, record)
      dirtyShards += id
    }
    ()
  }

  def remove(key: String): Unit = synchronized {
    ShardedCacheStore.withCurrentGeneration(root, generation) {
      val id = ShardedCacheStore.shardId(key, shardPrefixLength)
      ensureShardLoaded(id)
      shards.get(id).foreach { records =>
        if records.remove(key).nonEmpty then dirtyShards += id
      }
    }
    ()
  }

  def isShardCorrupt(key: String): Boolean = synchronized {
    ShardedCacheStore.withCurrentGeneration(root, generation) {
      val id = ShardedCacheStore.shardId(key, shardPrefixLength)
      ensureShardLoaded(id)
      corruptShards.contains(id)
    }.getOrElse(false)
  }

  def loadedShardCount: Int = synchronized {
    if ShardedCacheStore.isCurrentGeneration(root, generation) then loadedShards.size else 0
  }

  def recordCount: Int = synchronized {
    if ShardedCacheStore.isCurrentGeneration(root, generation) then shards.valuesIterator.map(_.size).sum else 0
  }

  def dirtyShardCount: Int = synchronized {
    if ShardedCacheStore.isCurrentGeneration(root, generation) then dirtyShards.size else 0
  }

  def flush(): Boolean = synchronized {
    ShardedCacheStore
      .withCurrentGeneration(root, generation) {
        dirtyShards.toVector.foldLeft(true) { (ok, id) =>
          val written = writeShard(id)
          if written then dirtyShards -= id
          written && ok
        }
      }
      .getOrElse(false)
  }

  private def ensureShardLoaded(id: String): Unit =
    if loadedShards.contains(id) then return
    ShardedCacheStore.readShard(root, id, layerMagic, version, codec) match
      case Right(records) =>
        if records.nonEmpty then shards.update(id, mutable.Map.from(records))
      case Left(_) =>
        ShardedCacheStore.deleteIfExists(ShardedCacheStore.shardPath(root, id))
        corruptShards += id
    loadedShards += id

  private def writeShard(id: String): Boolean =
    val records = shards.get(id).map(_.toVector).getOrElse(Vector.empty).sortBy(_._1)
    val path = ShardedCacheStore.shardPath(root, id)
    val temp = path.resolveSibling(s"${path.getFileName}.tmp")
    try
      if records.isEmpty then
        Files.deleteIfExists(path)
      else
        Option(path.getParent).foreach(Files.createDirectories(_))
        var output: DataOutputStream = null
        try
          output =
            new DataOutputStream(
              new BufferedOutputStream(Files.newOutputStream(temp), ShardedCacheStore.StreamBufferSize)
            )
          output.writeUTF(layerMagic)
          output.writeInt(version)
          output.writeInt(records.size)
          records.foreach { case (key, record) =>
            output.writeUTF(key)
            codec.write(output, record)
          }
        finally if output != null then output.close()
        try Files.move(temp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        catch case _: java.nio.file.AtomicMoveNotSupportedException =>
          Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING)
      true
    catch
      case NonFatal(_) =>
        ShardedCacheStore.deleteIfExists(temp)
        false

private[sc4menu] object ShardedCacheStore:
  private[cache] val StreamBufferSize: Int = 1024 * 1024
  private[cache] val DefaultShardPrefixLength: Int = 2
  private final class RootState:
    val lock = ReentrantReadWriteLock()
    var generation = 0L

  private val rootStates = ConcurrentHashMap[Path, RootState]()

  def open[A](
      root: Path,
      layerMagic: String,
      version: Int,
      keys: Iterable[String],
      codec: ShardedCacheCodec[A],
      progressLabel: String = "Loading packed cache shards",
      progress: String => Unit = _ => (),
      loadMode: ShardedCacheLoadMode = ShardedCacheLoadMode.Eager,
      shardPrefixLength: Int = DefaultShardPrefixLength,
      cancelIfRequested: () => Unit = () => ()
  ): ShardedCacheSession[A] =
    require(shardPrefixLength > 0, "shardPrefixLength must be positive")
    val normalizedRoot = normalizeRoot(root)
    val generation = currentGeneration(normalizedRoot)
    val shardIds = keys.iterator.map(shardId(_, shardPrefixLength)).toSet
    val shards = mutable.Map.empty[String, mutable.Map[String, A]]
    val corrupt = mutable.Set.empty[String]
    val loaded = mutable.Set.empty[String]

    if loadMode == ShardedCacheLoadMode.Eager then
      withCurrentGeneration(normalizedRoot, generation) {
        val orderedShardIds = shardIds.toVector.sorted
        orderedShardIds.zipWithIndex.foreach { case (id, index) =>
          cancelIfRequested()
          readShard(normalizedRoot, id, layerMagic, version, codec) match
            case Right(records) =>
              if records.nonEmpty then shards.update(id, mutable.Map.from(records))
            case Left(_) =>
              deleteIfExists(shardPath(normalizedRoot, id))
              corrupt += id
          loaded += id
          reportProgress(progress, progressLabel, index + 1, orderedShardIds.size)
        }
      }
    ShardedCacheSession(normalizedRoot, layerMagic, version, codec, shardPrefixLength, generation, shards, corrupt, loaded, mutable.Set.empty)

  def deleteTree(root: Path): Unit =
    val normalizedRoot = normalizeRoot(root)
    val state = rootState(normalizedRoot)
    val writeLock = state.lock.writeLock()
    writeLock.lock()
    try
      state.generation += 1
      deleteTreeUnlocked(normalizedRoot)
    finally writeLock.unlock()

  def shardId(key: String): String =
    shardId(key, DefaultShardPrefixLength)

  def shardId(key: String, prefixLength: Int): String =
    require(prefixLength > 0, "prefixLength must be positive")
    key.take(prefixLength).toLowerCase

  private[cache] def shardPath(root: Path, id: String): Path =
    root.resolve("shards").resolve(s"$id.bin")

  private[cache] def readShard[A](
      root: Path,
      id: String,
      layerMagic: String,
      version: Int,
      codec: ShardedCacheCodec[A]
  ): Either[String, Map[String, A]] =
    val path = shardPath(root, id)
    if !Files.exists(path) then Right(Map.empty)
    else
      var input: DataInputStream = null
      try
        input =
          new DataInputStream(
            new BufferedInputStream(Files.newInputStream(path), StreamBufferSize)
          )
        val magic = input.readUTF()
        val shardVersion = input.readInt()
        if magic != layerMagic then Left(s"Unexpected packed cache magic: $magic")
        else if shardVersion != version then Left(s"Unsupported packed cache version: $shardVersion")
        else
          val count = input.readInt()
          val records =
            (0 until count).map { _ =>
              input.readUTF() -> codec.read(input)
            }.toMap
          Right(records)
      catch case NonFatal(error) => Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
      finally if input != null then input.close()

  private[cache] def deleteIfExists(path: Path): Unit =
    try Files.deleteIfExists(path)
    catch case NonFatal(_) => ()

  private[cache] def withCurrentGeneration[A](root: Path, generation: Long)(body: => A): Option[A] =
    val state = rootState(root)
    val readLock = state.lock.readLock()
    readLock.lock()
    try Option.when(state.generation == generation)(body)
    finally readLock.unlock()

  private[cache] def isCurrentGeneration(root: Path, generation: Long): Boolean =
    val state = rootState(root)
    val readLock = state.lock.readLock()
    readLock.lock()
    try state.generation == generation
    finally readLock.unlock()

  private def currentGeneration(root: Path): Long =
    val state = rootState(root)
    val readLock = state.lock.readLock()
    readLock.lock()
    try state.generation
    finally readLock.unlock()

  private def rootState(root: Path): RootState =
    rootStates.computeIfAbsent(normalizeRoot(root), _ => RootState())

  private def normalizeRoot(root: Path): Path =
    root.toAbsolutePath.normalize()

  private def deleteTreeUnlocked(root: Path): Unit =
    if Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => deleteIfExists(path))
      finally paths.close()

  private def reportProgress(progress: String => Unit, label: String, done: Int, total: Int): Unit =
    if total > 0 then
      val interval = math.max(1, total / 40)
      if done == total || done % interval == 0 then progress(s"$label: $done of $total")
