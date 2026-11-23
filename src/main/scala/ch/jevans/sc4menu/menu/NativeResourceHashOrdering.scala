package ch.jevans.sc4menu.menu

/** Shared approximation of the native hash-table capacities used by SC4 resource collections. */
object NativeResourceHashOrdering:
  def bucketCountForCandidateCount(candidateCount: Int): Int =
    val requested = math.max(MinimumNativeCapacity, candidateCount)
    NativePrimeCapacities.find(_ >= requested).getOrElse(NativePrimeCapacities.last)

  def bucketIndex(instanceId: Int, bucketCount: Int): Long =
    if bucketCount <= 0 then Long.MaxValue
    else MenuDisplayOrdering.unsigned(instanceId) % bucketCount.toLong

  // Prime capacity table copied from the native executable's hash-table constructor.
  private val NativePrimeCapacities: Vector[Int] =
    Vector(
      53,
      97,
      193,
      389,
      769,
      1543,
      3079,
      6151,
      12289,
      24593,
      49157,
      98317,
      196613,
      393241,
      786433,
      1572869,
      3145739,
      6291469,
      12582917,
      25165843,
      50331653,
      100663319,
      201326611,
      402653189,
      805306457,
      1610612741
    )

  private val MinimumNativeCapacity: Int =
    100
