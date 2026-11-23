package ch.jevans.sc4menu.util

import java.nio.charset.StandardCharsets
import scala.collection.mutable

object StableInstanceIds:
  def stable(seed: String): Int =
    val bytes = seed.getBytes(StandardCharsets.UTF_8)
    var hash = 0x811c9dc5
    bytes.foreach { byte =>
      hash ^= byte & 0xff
      hash *= 0x01000193
    }
    hash

  def unique(seed: String, usedInstances: mutable.Set[Int]): Int =
    unique(seed, usedInstances, _ => false)

  def unique(seed: String, usedInstances: mutable.Set[Int], isUnavailable: Int => Boolean): Int =
    Iterator
      .iterate(0)(_ + 1)
      .map(attempt => stable(s"$seed|$attempt"))
      .find(candidate => !usedInstances.contains(candidate) && !isUnavailable(candidate))
      .map { candidate =>
        usedInstances += candidate
        candidate
      }
      .getOrElse(throw IllegalStateException("Could not allocate generated instance ID"))
