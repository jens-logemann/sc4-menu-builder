package ch.jevans.sc4menu.cache

private[cache] object ExemplarParseTimingDetails:
  def merge(left: Map[String, Int], right: Map[String, Int]): Map[String, Int] =
    if left.isEmpty then right
    else if right.isEmpty then left
    else
      right.foldLeft(left) { case (merged, (key, count)) =>
        merged.updated(key, merged.getOrElse(key, 0) + count)
      }

  def fallbackDetails(counts: Map[String, Int]): Vector[(String, Any)] =
    counts.toVector
      .sortBy(_._1)
      .map { case (reason, count) => s"fastParserFallback.$reason" -> count }
