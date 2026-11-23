package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.menu.EntryDisplayResolveOptions
import ch.jevans.sc4menu.model.{Hex, StandardSubmenuIds, TopLevelMenuIds}
import ch.jevans.sc4menu.perf.{PerformanceBudget, PerformanceDetailExpectation, PerformanceDetailPredicate, PerformanceForbiddenDetailExpectation, PerformanceExpectations}
import ch.jevans.sc4menu.util.Parallelism
import ch.jevans.sc4menu.workspace.PluginManifestStartupMode
import java.nio.file.Path

private[ui] enum AllEntryDisplayBenchmarkMode(val label: String, val options: EntryDisplayResolveOptions):
  case Names extends AllEntryDisplayBenchmarkMode("names", EntryDisplayResolveOptions.NamesOnly)
  case Text extends AllEntryDisplayBenchmarkMode("text", EntryDisplayResolveOptions.TextOnly)
  case Icons extends AllEntryDisplayBenchmarkMode("icons", EntryDisplayResolveOptions.Full)

private[ui] enum DraftMode(val label: String):
  case Preview extends DraftMode("preview")
  case Live extends DraftMode("live")

private[ui] final case class PerformanceScenarioOptions(
    scenarios: Vector[String],
    iterations: Int,
    parallelism: Int,
    parentId: Option[String],
    entrySearch: String,
    treeSearch: String,
    draftMoveSearch: String,
    draftMoveTargetParentId: String,
    draftMoveDeepHealth: Boolean,
    draftMode: DraftMode,
    allEntryDisplay: AllEntryDisplayBenchmarkMode,
    inspectRows: Boolean,
    printProgress: Boolean,
    pluginManifestMode: PluginManifestStartupMode,
    pluginsFolder: Option[Path],
    gameDataFolder: Option[Path],
    localeDatFile: Option[Path],
    outputFolder: Option[Path],
    canonicalTreeSourceFolder: Option[Path],
    reportJson: Option[Path],
    budget: PerformanceBudget,
    expectations: PerformanceExpectations
):
  def applyTo(config: AppConfig): AppConfig =
    val withPlugins = pluginsFolder.map(config.withPluginsFolder).getOrElse(config)
    withPlugins.copy(
      gameDataFolder = gameDataFolder.orElse(withPlugins.gameDataFolder),
      localeDatFile = localeDatFile.orElse(withPlugins.localeDatFile),
      outputFolder = outputFolder.getOrElse(withPlugins.outputFolder),
      canonicalTreeSourceFolder = canonicalTreeSourceFolder.orElse(withPlugins.canonicalTreeSourceFolder)
    )

private[ui] object PerformanceScenarioOptions:
  private[ui] val DefaultScenarios = Vector("tree", "selected-menu", "all-entries", "export-preview")
  private[ui] val AllScenarios =
    DefaultScenarios ++ Vector(
      "draft-move",
      "resource-edit-preview",
      "post-export-refresh",
      "prewarm-sequence",
      "restored-all-entries-startup",
      "manifest-validation"
    )


  val FirstSubmenuParent = "__first-submenu__"

  def parse(args: Vector[String]): PerformanceScenarioOptions =
    val parsed =
      args.foldLeft(default):
        case (options, arg) =>
          arg match
            case "--all" =>
              options.copy(scenarios = AllScenarios)
            case value if value.startsWith("--scenario=") =>
              options.copy(scenarios = scenarioList(value.stripPrefix("--scenario=")))
            case value if value.startsWith("--iterations=") =>
              options.copy(iterations = value.stripPrefix("--iterations=").toIntOption.filter(_ > 0).getOrElse(options.iterations))
            case value if value.startsWith("--parallelism=") =>
              options.copy(parallelism = value.stripPrefix("--parallelism=").toIntOption.filter(_ > 0).getOrElse(options.parallelism))
            case value if value.startsWith("--parent=") =>
              options.copy(parentId = parentId(value.stripPrefix("--parent=")))
            case "--all-entries" =>
              options.copy(parentId = None)
            case value if value.startsWith("--entry-search=") =>
              options.copy(entrySearch = value.stripPrefix("--entry-search="))
            case value if value.startsWith("--tree-search=") =>
              options.copy(treeSearch = value.stripPrefix("--tree-search=").toLowerCase(java.util.Locale.ROOT))
            case value if value.startsWith("--draft-move-search=") =>
              options.copy(draftMoveSearch = value.stripPrefix("--draft-move-search="))
            case value if value.startsWith("--draft-move-target=") =>
              options.copy(draftMoveTargetParentId = parentId(value.stripPrefix("--draft-move-target=")).getOrElse(options.draftMoveTargetParentId))
            case "--draft-move-deep-health" =>
              options.copy(draftMoveDeepHealth = true)
            case value if value.startsWith("--draft-mode=") =>
              options.copy(draftMode = draftMode(value.stripPrefix("--draft-mode="), options.draftMode))
            case value if value.startsWith("--all-entry-display=") =>
              options.copy(allEntryDisplay = allEntryDisplay(value.stripPrefix("--all-entry-display="), options.allEntryDisplay))
            case "--progress" =>
              options.copy(printProgress = true)
            case "--inspect-rows" =>
              options.copy(inspectRows = true)
            case "--use-cached-manifest" =>
              options.copy(pluginManifestMode = PluginManifestStartupMode.UseCachedIfAvailable)
            case "--force-plugin-scan" =>
              options.copy(pluginManifestMode = PluginManifestStartupMode.ForceScan)
            case value if value.startsWith("--plugin-manifest-mode=") =>
              options.copy(pluginManifestMode = pluginManifestMode(value.stripPrefix("--plugin-manifest-mode="), options.pluginManifestMode))
            case value if value.startsWith("--plugins=") =>
              options.copy(pluginsFolder = path(value.stripPrefix("--plugins=")))
            case value if value.startsWith("--game-data=") =>
              options.copy(gameDataFolder = path(value.stripPrefix("--game-data=")))
            case value if value.startsWith("--locale=") =>
              options.copy(localeDatFile = path(value.stripPrefix("--locale=")))
            case value if value.startsWith("--output=") =>
              options.copy(outputFolder = path(value.stripPrefix("--output=")))
            case value if value.startsWith("--canonical-tree=") =>
              options.copy(canonicalTreeSourceFolder = path(value.stripPrefix("--canonical-tree=")))
            case value if value.startsWith("--scotty=") =>
              options.copy(canonicalTreeSourceFolder = path(value.stripPrefix("--scotty=")))
            case value if value.startsWith("--report-json=") =>
              options.copy(reportJson = path(value.stripPrefix("--report-json=")))
            case value if value.startsWith("--json=") =>
              options.copy(reportJson = path(value.stripPrefix("--json=")))
            case value if value.startsWith("--max-wall-ms=") =>
              options.copy(budget = options.budget.copy(maxWallClock = durationMillis(value.stripPrefix("--max-wall-ms="))))
            case value if value.startsWith("--max-span-ms=") =>
              options.copy(budget = options.budget.copy(maxSpans = options.budget.maxSpans ++ spanBudget(value.stripPrefix("--max-span-ms="))))
            case value if value.startsWith("--require-detail=") =>
              options.copy(expectations =
                options.expectations.copy(requiredDetails =
                  options.expectations.requiredDetails ++ detailPair(value.stripPrefix("--require-detail=")).toVector
                )
              )
            case value if value.startsWith("--require-span=") =>
              options.copy(expectations =
                options.expectations.copy(requiredSpans = options.expectations.requiredSpans :+ value.stripPrefix("--require-span="))
              )
            case value if value.startsWith("--require-span-detail=") =>
              options.copy(expectations =
                options.expectations.copy(requiredSpanDetails =
                  options.expectations.requiredSpanDetails ++ detailExpectation(
                    value.stripPrefix("--require-span-detail="),
                    expected => Some(PerformanceDetailPredicate.Equals(expected))
                  ).toVector
                )
              )
            case value if value.startsWith("--require-span-detail-gt=") =>
              options.copy(expectations =
                options.expectations.copy(requiredSpanDetails =
                  options.expectations.requiredSpanDetails ++ detailExpectation(
                    value.stripPrefix("--require-span-detail-gt="),
                    expected => expected.toLongOption.map(PerformanceDetailPredicate.GreaterThan.apply)
                  ).toVector
                )
              )
            case value if value.startsWith("--require-span-detail-ge=") =>
              options.copy(expectations =
                options.expectations.copy(requiredSpanDetails =
                  options.expectations.requiredSpanDetails ++ detailExpectation(
                    value.stripPrefix("--require-span-detail-ge="),
                    expected => expected.toLongOption.map(PerformanceDetailPredicate.GreaterThanOrEqual.apply)
                  ).toVector
                )
              )
            case value if value.startsWith("--forbid-span-detail=") =>
              options.copy(expectations =
                options.expectations.copy(forbiddenSpanDetails =
                  options.expectations.forbiddenSpanDetails ++ forbiddenDetailExpectation(
                    value.stripPrefix("--forbid-span-detail="),
                    expected => Some(PerformanceDetailPredicate.Equals(expected))
                  ).toVector
                )
              )
            case value if value.startsWith("--require-event=") =>
              options.copy(expectations =
                options.expectations.copy(requiredEvents = options.expectations.requiredEvents :+ value.stripPrefix("--require-event="))
              )
            case value if value.startsWith("--require-event-detail=") =>
              options.copy(expectations =
                options.expectations.copy(requiredEventDetails =
                  options.expectations.requiredEventDetails ++ detailExpectation(
                    value.stripPrefix("--require-event-detail="),
                    expected => Some(PerformanceDetailPredicate.Equals(expected))
                  ).toVector
                )
              )
            case value if value.startsWith("--require-event-detail-gt=") =>
              options.copy(expectations =
                options.expectations.copy(requiredEventDetails =
                  options.expectations.requiredEventDetails ++ detailExpectation(
                    value.stripPrefix("--require-event-detail-gt="),
                    expected => expected.toLongOption.map(PerformanceDetailPredicate.GreaterThan.apply)
                  ).toVector
                )
              )
            case value if value.startsWith("--require-event-detail-ge=") =>
              options.copy(expectations =
                options.expectations.copy(requiredEventDetails =
                  options.expectations.requiredEventDetails ++ detailExpectation(
                    value.stripPrefix("--require-event-detail-ge="),
                    expected => expected.toLongOption.map(PerformanceDetailPredicate.GreaterThanOrEqual.apply)
                  ).toVector
                )
              )
            case value if value.startsWith("--forbid-event-detail=") =>
              options.copy(expectations =
                options.expectations.copy(forbiddenEventDetails =
                  options.expectations.forbiddenEventDetails ++ forbiddenDetailExpectation(
                    value.stripPrefix("--forbid-event-detail="),
                    expected => Some(PerformanceDetailPredicate.Equals(expected))
                  ).toVector
                )
              )
            case _ =>
              options
    parsed.copy(scenarios = normalizeScenarios(parsed.scenarios))

  private val default: PerformanceScenarioOptions =
    PerformanceScenarioOptions(
      scenarios = DefaultScenarios,
      iterations = 1,
      parallelism = Parallelism.defaultDbpfParallelism,
      parentId = Some(Hex.u32(TopLevelMenuIds.Fire)),
      entrySearch = "",
      treeSearch = "",
      draftMoveSearch = "Sears Grand",
      draftMoveTargetParentId = Hex.u32(StandardSubmenuIds.PloppableCsMedium),
      draftMoveDeepHealth = false,
      draftMode = DraftMode.Preview,
      allEntryDisplay = AllEntryDisplayBenchmarkMode.Text,
      inspectRows = false,
      printProgress = false,
      pluginManifestMode = PluginManifestStartupMode.ScanAndCompare,
      pluginsFolder = None,
      gameDataFolder = None,
      localeDatFile = None,
      outputFolder = None,
      canonicalTreeSourceFolder = None,
      reportJson = None,
      budget = PerformanceBudget(),
      expectations = PerformanceExpectations()
    )

  private def scenarioList(value: String): Vector[String] =
    value
      .split(',')
      .iterator
      .map(_.trim.toLowerCase(java.util.Locale.ROOT))
      .filter(_.nonEmpty)
      .toVector

  private def allEntryDisplay(value: String, fallback: AllEntryDisplayBenchmarkMode): AllEntryDisplayBenchmarkMode =
    value.toLowerCase(java.util.Locale.ROOT) match
      case "names" | "name" | "names-only" => AllEntryDisplayBenchmarkMode.Names
      case "text" | "texts" | "descriptions" | "details" => AllEntryDisplayBenchmarkMode.Text
      case "icons" | "full" | "with-icons" => AllEntryDisplayBenchmarkMode.Icons
      case _ => fallback

  private def draftMode(value: String, fallback: DraftMode): DraftMode =
    value.toLowerCase(java.util.Locale.ROOT) match
      case "live" => DraftMode.Live
      case "preview" => DraftMode.Preview
      case _ => fallback

  private def normalizeScenarios(scenarios: Vector[String]): Vector[String] =
    val normalized =
      if scenarios.contains("all") then AllScenarios
      else scenarios
    normalized.distinct.filter(AllScenarios.toSet + "snapshot")

  private def parentId(value: String): Option[String] =
    value.trim.toLowerCase(java.util.Locale.ROOT) match
      case "all"  => None
      case "fire" => Some(Hex.u32(TopLevelMenuIds.Fire))
      case "first-submenu" | "first-button" => Some(FirstSubmenuParent)
      case other  => Some(Hex.parseU32(other).map(Hex.u32).getOrElse(value.trim))

  private def path(value: String): Option[Path] =
    Option(value).map(_.trim).filter(_.nonEmpty).map(Path.of(_))

  private def durationMillis(value: String): Option[scala.concurrent.duration.Duration] =
    value.trim.toLongOption.filter(_ >= 0).map(millis => scala.concurrent.duration.Duration(millis, "millis"))

  private def spanBudget(value: String): Map[String, scala.concurrent.duration.Duration] =
    val separator = value.lastIndexOf(':')
    if separator <= 0 || separator == value.length - 1 then Map.empty
    else
      durationMillis(value.substring(separator + 1)) match
        case Some(duration) => Map(value.substring(0, separator) -> duration)
        case None           => Map.empty

  private def detailPair(value: String): Option[(String, String)] =
    val separator = value.indexOf('=')
    Option.when(separator > 0 && separator < value.length - 1)(
      value.substring(0, separator) -> value.substring(separator + 1)
    )

  private def detailExpectation(
      value: String,
      predicate: String => Option[PerformanceDetailPredicate]
  ): Option[PerformanceDetailExpectation] =
    val labelSeparator = value.lastIndexOf(':')
    if labelSeparator <= 0 || labelSeparator == value.length - 1 then None
    else
      detailPair(value.substring(labelSeparator + 1)).flatMap { case (key, expected) =>
        predicate(expected).map(PerformanceDetailExpectation(value.substring(0, labelSeparator), key, _))
      }

  private def forbiddenDetailExpectation(
      value: String,
      predicate: String => Option[PerformanceDetailPredicate]
  ): Option[PerformanceForbiddenDetailExpectation] =
    val labelSeparator = value.lastIndexOf(':')
    if labelSeparator <= 0 || labelSeparator == value.length - 1 then None
    else
      val labelPattern = value.substring(0, labelSeparator)
      val detail = value.substring(labelSeparator + 1)
      detailPair(detail) match
        case Some((key, expected)) =>
          predicate(expected).map(value => PerformanceForbiddenDetailExpectation(labelPattern, key, Some(value)))
        case None =>
          Option.when(detail.nonEmpty)(PerformanceForbiddenDetailExpectation(labelPattern, detail, None))

  private def pluginManifestMode(value: String, fallback: PluginManifestStartupMode): PluginManifestStartupMode =
    value.trim.toLowerCase(java.util.Locale.ROOT) match
      case "cached" | "cached-manifest" | "use-cached" => PluginManifestStartupMode.UseCachedIfAvailable
      case "force" | "force-scan" | "filesystem"      => PluginManifestStartupMode.ForceScan
      case "compare" | "scan-and-compare"             => PluginManifestStartupMode.ScanAndCompare
      case _                                           => fallback
