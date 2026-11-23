package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.{DbpfPackageMetadataReadProfile, DbpfResourceReadFailure, ExemplarPropertySnapshot, ExemplarSnapshotReadProfile}

private[cache] enum ExemplarCacheMiss:
  case Missing, StaleOrUnreadable

/** Reader-attributed task costs; reused DBPF time is not an additional read. */
private[cache] final case class ExemplarParseMetrics(
    decodeNanos: Long,
    contentDecodeNanos: Long,
    propertyExtractNanos: Long,
    fastParserSnapshots: Int,
    scdbpfFallbackSnapshots: Int,
    fastParserFallbackReasons: Map[String, Int],
    candidateCount: Int,
    dbpfReadNanos: Long
)

private[cache] object ExemplarParseMetrics:
  def fromStandaloneProfile(profile: ExemplarSnapshotReadProfile): ExemplarParseMetrics =
    ExemplarParseMetrics(profile.exemplarDecodeNanos, profile.exemplarContentDecodeNanos,
      profile.exemplarPropertyExtractNanos, profile.fastParserSnapshots, profile.scdbpfFallbackSnapshots,
      profile.fastParserFallbackReasons, profile.candidateCount, profile.dbpfReadNanos)

private[cache] final case class PackageExemplarDecode(
    snapshots: Vector[ExemplarPropertySnapshot],
    metrics: ExemplarParseMetrics,
    failures: Vector[DbpfResourceReadFailure],
    cacheMiss: ExemplarCacheMiss
)

private[cache] object PackageExemplarDecode:
  def fromProfile(profile: DbpfPackageMetadataReadProfile, cacheMiss: ExemplarCacheMiss): PackageExemplarDecode =
    PackageExemplarDecode(profile.snapshots,
      ExemplarParseMetrics(profile.exemplarDecodeNanos, profile.exemplarContentDecodeNanos,
        profile.exemplarPropertyExtractNanos, profile.fastParserSnapshots, profile.scdbpfFallbackSnapshots,
        profile.fastParserFallbackReasons, profile.candidateCount, profile.dbpfReadNanos),
      profile.failures, cacheMiss)
