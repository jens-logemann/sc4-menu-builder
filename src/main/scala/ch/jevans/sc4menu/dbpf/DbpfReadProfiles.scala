package ch.jevans.sc4menu.dbpf

final case class DbpfIndexReadProfile(
    index: DbpfIndex,
    dbpfReadNanos: Long,
    directoryDecodeNanos: Long,
    entryCount: Int
)

final case class ExemplarSnapshotReadProfile(
    snapshots: Vector[ExemplarPropertySnapshot],
    dbpfReadNanos: Long,
    exemplarDecodeNanos: Long,
    exemplarContentDecodeNanos: Long,
    exemplarPropertyExtractNanos: Long,
    fastParserSnapshots: Int,
    scdbpfFallbackSnapshots: Int,
    fastParserFallbackReasons: Map[String, Int],
    entryCount: Int,
    candidateCount: Int,
    failures: Vector[DbpfResourceReadFailure] = Vector.empty
)

final case class DbpfPackageMetadataReadProfile(
    index: DbpfIndex,
    snapshots: Vector[ExemplarPropertySnapshot],
    dbpfReadNanos: Long,
    directoryDecodeNanos: Long,
    exemplarDecodeNanos: Long,
    exemplarContentDecodeNanos: Long,
    exemplarPropertyExtractNanos: Long,
    fastParserSnapshots: Int,
    scdbpfFallbackSnapshots: Int,
    fastParserFallbackReasons: Map[String, Int],
    entryCount: Int,
    candidateCount: Int,
    failures: Vector[DbpfResourceReadFailure] = Vector.empty
)
