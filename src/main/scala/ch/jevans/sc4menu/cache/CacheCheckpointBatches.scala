package ch.jevans.sc4menu.cache

private[cache] object CacheCheckpointBatches:
  def byShard[A](
      items: Vector[A],
      key: A => String,
      order: A => Int,
      shardGroupCount: Int
  ): Vector[Vector[A]] =
    if items.isEmpty then Vector.empty
    else
      val groupSize = math.max(1, shardGroupCount)
      items
        .groupBy(item => ShardedCacheStore.shardId(key(item)))
        .toVector
        .sortBy(_._1)
        .grouped(groupSize)
        .map(groups => groups.flatMap(_._2).sortBy(order).toVector)
        .toVector
