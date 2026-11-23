package ch.jevans.sc4menu.cache

import java.security.MessageDigest

object CacheSemanticVersions:
  final case class Token(name: String, value: String)

  val ExemplarSnapshotProperties: Token =
    Token("exemplar-snapshot-properties", "2026-10-09-exemplar-failure-provenance")
  val PluginLoadOrder: Token =
    Token("plugin-load-order", "2026-06-11-windows-plugin-path-order")
  val PluginMetadataBundle: Token =
    Token("plugin-metadata-bundle", "2026-06-22-bundle-cache-semantics")
  val StartupMenuGraph: Token =
    Token("startup-menu-graph", "2026-06-22-startup-menu-facts")
  val VanillaPlacementRules: Token =
    Token("vanilla-placement-rules", "2026-07-04-later-lot-alias-blocker")
  val DisplaySnapshotBinding: Token =
    Token("display-snapshot-binding", "2026-06-22-targeted-display-snapshots")
  val TreeEntrySummaryRules: Token =
    Token("tree-entry-summary-rules", "2026-07-04-later-lot-alias-blocker")
  val EntryDisplayResourceSelection: Token =
    Token("entry-display-resource-selection", "2026-10-09-all-resource-failure-provenance")
  val EntryDisplayNameSearch: Token =
    Token("entry-display-name-search", "2026-06-30-active-vanilla-display-precedence")
  val EntryRowSearch: Token =
    Token("entry-row-search", "2026-07-12-pending-managed-placement-projection")

  val PluginMetadataBundleDependencies: Vector[Token] =
    Vector(
      ExemplarSnapshotProperties,
      PluginLoadOrder,
      PluginMetadataBundle
    )

  val StartupMenuGraphDependencies: Vector[Token] =
    PluginMetadataBundleDependencies ++ Vector(StartupMenuGraph, EntryDisplayResourceSelection)

  val PluginVanillaGraphDependencies: Vector[Token] =
    PluginMetadataBundleDependencies ++ Vector(
      VanillaPlacementRules,
      DisplaySnapshotBinding
    )

  val TreeEntrySummaryDependencies: Vector[Token] =
    PluginVanillaGraphDependencies :+ TreeEntrySummaryRules

  val EntryDisplayResourceDependencies: Vector[Token] =
    Vector(
      ExemplarSnapshotProperties,
      EntryDisplayResourceSelection
    )

  val ButtonResourceDependencies: Vector[Token] =
    EntryDisplayResourceDependencies

  val EntryDisplayNameSearchDependencies: Vector[Token] =
    EntryDisplayResourceDependencies :+ EntryDisplayNameSearch

  val EntryRowSearchStableDependencies: Vector[Token] =
    EntryDisplayNameSearchDependencies

  val EntryRowSnapshotDependencies: Vector[Token] =
    EntryDisplayNameSearchDependencies :+ EntryRowSearch

  val EntryRowSearchDependencies: Vector[Token] =
    EntryRowSnapshotDependencies

  def updateDigest(md: MessageDigest, label: String, tokens: Vector[Token]): Unit =
    CacheBinaryCodecs.updateDigest(md, s"semantic:$label")
    tokens.foreach { token =>
      CacheBinaryCodecs.updateDigest(md, token.name)
      CacheBinaryCodecs.updateDigest(md, token.value)
    }
end CacheSemanticVersions
