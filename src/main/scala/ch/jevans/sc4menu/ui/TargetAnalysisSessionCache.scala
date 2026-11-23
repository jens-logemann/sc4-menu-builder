package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{EntryDisplay, EntryDisplayResolution, EntryDisplayResolveOptions}

enum TargetAnalysisDisplayMode:
  case NamesOnly
  case TextOnly
  case IconImagesOnly
  case IconsOnly
  case WithIcons

object TargetAnalysisDisplayMode:
  def fromOptions(options: EntryDisplayResolveOptions): TargetAnalysisDisplayMode =
    if options.includeIcons && options.includeDescriptions then WithIcons
    else if options.includeIcons && !options.includeNames then IconImagesOnly
    else if options.includeIcons then IconsOnly
    else if options.includeDescriptions then TextOnly
    else NamesOnly

  def fromResult(result: TargetAnalysisResult): TargetAnalysisDisplayMode =
    if result.entryDisplaysIncludeIcons && result.entryDisplaysIncludeDescriptions then WithIcons
    else if result.entryDisplaysIncludeIcons && !result.entryDisplaysIncludeNames then IconImagesOnly
    else if result.entryDisplaysIncludeIcons then IconsOnly
    else if result.entryDisplaysIncludeDescriptions then TextOnly
    else NamesOnly

final case class TargetAnalysisCacheKey(parentId: Option[String], displayMode: TargetAnalysisDisplayMode)

final case class TargetAnalysisSessionCache(
    private val analysesByKey: Map[TargetAnalysisCacheKey, TargetAnalysisResult] = Map.empty,
    private val displayFallbackByParent: Map[Option[String], TargetAnalysisResult] = Map.empty
):
  @transient private var derivedByKey: Map[TargetAnalysisCacheKey, TargetAnalysisResult] = Map.empty

  def visible(parentId: Option[String]): Option[TargetAnalysisResult] =
    completeDisplay(parentId)
      .orElse(iconDisplayWithBestText(parentId))
      .orElse(exact(parentId, TargetAnalysisDisplayMode.TextOnly))
      .orElse(exact(parentId, TargetAnalysisDisplayMode.NamesOnly))
      .orElse(exact(parentId, TargetAnalysisDisplayMode.IconsOnly))

  def best(parentId: Option[String], requiredMode: TargetAnalysisDisplayMode): Option[TargetAnalysisResult] =
    requiredMode match
      case TargetAnalysisDisplayMode.WithIcons =>
        completeDisplay(parentId)
      case TargetAnalysisDisplayMode.IconsOnly =>
        completeDisplay(parentId)
          .orElse(iconDisplayWithBestText(parentId))
      case TargetAnalysisDisplayMode.IconImagesOnly =>
        iconImageDisplay(parentId)
      case TargetAnalysisDisplayMode.TextOnly =>
        completeDisplay(parentId)
          .orElse(
            exact(parentId, TargetAnalysisDisplayMode.TextOnly)
              .filter(result => result.complete && result.entryDisplaysIncludeDescriptions)
          )
      case TargetAnalysisDisplayMode.NamesOnly =>
        visible(parentId).filter(result => result.complete && result.entryDisplaysIncludeNames)

  def forEntryRows(
      parentId: Option[String],
      requiredMode: TargetAnalysisDisplayMode,
      current: Option[TargetAnalysisResult]
  ): Option[TargetAnalysisResult] =
    val scopedCurrent = current.filter(_.parentId == parentId)
    val primary = Vector(
      best(parentId, requiredMode),
      scopedCurrent.filter(TargetAnalysisSessionCache.resultSatisfies(_, requiredMode)),
      visible(parentId),
      scopedCurrent
    ).flatten.maxByOption(displayQualityScore)
    val fallback = rowDisplayFallback(parentId, includeSharedAllEntryDisplay = parentId.isEmpty && primary.nonEmpty)
    fallback match
      case Some(fallback) =>
        primary match
          case Some(result) => Some(withDisplayFallback(result, fallback))
          case None         => Some(fallback)
      case None =>
        primary

  def exact(parentId: Option[String], displayMode: TargetAnalysisDisplayMode): Option[TargetAnalysisResult] =
    analysesByKey.get(TargetAnalysisCacheKey(parentId, displayMode))

  def hasAllEntryText: Boolean =
    best(None, TargetAnalysisDisplayMode.TextOnly).nonEmpty

  def hasAllEntryNames: Boolean =
    visible(None).exists(result => result.complete && result.entryDisplaysIncludeNames)

  def hasAllEntryIcons: Boolean =
    iconImageDisplay(None).nonEmpty

  def hasAllEntryNamesForRows: Boolean =
    hasAllEntryNames || rowDisplayFallback(None, includeSharedAllEntryDisplay = false).exists(result => result.complete && result.entryDisplaysIncludeNames)

  def hasAllEntryIconsForRows: Boolean =
    hasAllEntryIcons || rowDisplayFallback(None, includeSharedAllEntryDisplay = false).exists(result => result.complete && result.entryDisplaysIncludeIcons)

  def allEntryDisplayForRows(requiredMode: TargetAnalysisDisplayMode): Option[TargetAnalysisResult] =
    forEntryRows(None, requiredMode, None)

  def updated(parentId: Option[String], displayOptions: EntryDisplayResolveOptions, result: TargetAnalysisResult): TargetAnalysisSessionCache =
    updated(TargetAnalysisCacheKey(parentId, TargetAnalysisDisplayMode.fromOptions(displayOptions)), result)

  def updated(result: TargetAnalysisResult): TargetAnalysisSessionCache =
    updated(TargetAnalysisCacheKey(result.parentId, TargetAnalysisDisplayMode.fromResult(result)), result)

  def withoutScopes(scopes: Set[Option[String]]): TargetAnalysisSessionCache =
    val displayFallbacks =
      scopes.flatMap(parentId => visible(parentId).map(parentId -> _)).toMap
    copy(
      analysesByKey = analysesByKey.filterNot { case (key, _) => scopes.contains(key.parentId) },
      displayFallbackByParent = displayFallbackByParent ++ displayFallbacks
    )

  def withoutAnalysesPreservingDisplayFallbacks: TargetAnalysisSessionCache =
    val parentIds = analysesByKey.keysIterator.map(_.parentId).toSet
    val displayFallbacks =
      parentIds.flatMap(parentId => visible(parentId).map(parentId -> _)).toMap
    copy(
      analysesByKey = Map.empty,
      displayFallbackByParent = displayFallbackByParent ++ displayFallbacks
    )

  def valuesIterator: Iterator[TargetAnalysisResult] =
    analysesByKey.valuesIterator

  def isEmpty: Boolean =
    analysesByKey.isEmpty

  private def updated(key: TargetAnalysisCacheKey, result: TargetAnalysisResult): TargetAnalysisSessionCache =
    if !result.scopeCoverage.isFull then this
    else
      copy(
        analysesByKey = analysesByKey.updated(key, result),
        displayFallbackByParent =
          if result.complete && result.entryDisplaysIncludeIcons && result.entryDisplaysIncludeDescriptions then
            displayFallbackByParent - result.parentId
          else displayFallbackByParent
      )

  private def completeDisplay(parentId: Option[String]): Option[TargetAnalysisResult] =
    exact(parentId, TargetAnalysisDisplayMode.WithIcons)
      .filter(result => result.complete && result.entryDisplaysIncludeIcons && result.entryDisplaysIncludeDescriptions)
      .orElse {
        for
          icons <- iconImageDisplay(parentId)
          text <- exact(parentId, TargetAnalysisDisplayMode.TextOnly).filter(result => result.complete && result.entryDisplaysIncludeDescriptions)
        yield derived(parentId, TargetAnalysisDisplayMode.WithIcons) {
          mergeDisplayCoverage(icons, text)
        }
      }

  private def iconDisplayWithBestText(parentId: Option[String]): Option[TargetAnalysisResult] =
    iconImageDisplay(parentId)
      .map { icons =>
        exact(parentId, TargetAnalysisDisplayMode.TextOnly)
          .filter(_.complete)
          .orElse(exact(parentId, TargetAnalysisDisplayMode.NamesOnly).filter(_.complete))
          .map { text =>
            val mode =
              if text.entryDisplaysIncludeDescriptions then TargetAnalysisDisplayMode.WithIcons
              else TargetAnalysisDisplayMode.IconsOnly
            derived(parentId, mode) {
              mergeDisplayCoverage(icons, text)
            }
          }
          .getOrElse(icons)
      }

  private def derived(
      parentId: Option[String],
      displayMode: TargetAnalysisDisplayMode
  )(build: => TargetAnalysisResult): TargetAnalysisResult =
    synchronized {
      val key = TargetAnalysisCacheKey(parentId, displayMode)
      derivedByKey.get(key) match
        case Some(result) =>
          result
        case None =>
          val result = build
          derivedByKey = derivedByKey.updated(key, result)
          result
    }

  private def iconImageDisplay(parentId: Option[String]): Option[TargetAnalysisResult] =
    exact(parentId, TargetAnalysisDisplayMode.WithIcons)
      .filter(result => result.complete && result.entryDisplaysIncludeIcons)
      .orElse(
        exact(parentId, TargetAnalysisDisplayMode.IconsOnly)
          .filter(result => result.complete && result.entryDisplaysIncludeIcons)
      )
      .orElse(
        exact(parentId, TargetAnalysisDisplayMode.IconImagesOnly)
          .filter(result => result.complete && result.entryDisplaysIncludeIcons)
      )

  private def rowDisplayFallback(parentId: Option[String], includeSharedAllEntryDisplay: Boolean): Option[TargetAnalysisResult] =
    parentId match
      case Some(_) =>
        displayFallbackByParent.get(parentId)
      case None if includeSharedAllEntryDisplay =>
        val shared =
          (displayFallbackByParent.valuesIterator ++ analysesByKey.valuesIterator)
            .filter(result => result.complete && result.entryDisplays.displaysByKey.nonEmpty)
            .toVector
        shared match
          case Vector() => None
          case values =>
            Some(
              values.reduce(mergeDisplayCoverage).copy(
                parentId = None,
                message = "shared row display fallback"
              )
            )
      case None =>
        displayFallbackByParent.get(None)

  private def mergeDisplayCoverage(iconResult: TargetAnalysisResult, textResult: TargetAnalysisResult): TargetAnalysisResult =
    iconResult.copy(
      entryDisplays = mergeDisplayResolutions(iconResult.entryDisplays, textResult.entryDisplays),
      diagnostics = (iconResult.diagnostics ++ textResult.diagnostics).distinct,
      entryDisplaysIncludeNames = iconResult.entryDisplaysIncludeNames || textResult.entryDisplaysIncludeNames,
      entryDisplaysIncludeIcons = iconResult.entryDisplaysIncludeIcons || textResult.entryDisplaysIncludeIcons,
      entryDisplaysIncludeDescriptions = iconResult.entryDisplaysIncludeDescriptions || textResult.entryDisplaysIncludeDescriptions,
      phaseTimings = iconResult.phaseTimings ++ textResult.phaseTimings
    )

  private def withDisplayFallback(primary: TargetAnalysisResult, fallback: TargetAnalysisResult): TargetAnalysisResult =
    primary.copy(
      entryDisplays = mergeDisplayResolutions(primary.entryDisplays, fallback.entryDisplays),
      diagnostics = (primary.diagnostics ++ fallback.diagnostics).distinct,
      entryDisplaysIncludeNames = primary.entryDisplaysIncludeNames || fallback.entryDisplaysIncludeNames,
      entryDisplaysIncludeIcons = primary.entryDisplaysIncludeIcons || fallback.entryDisplaysIncludeIcons,
      entryDisplaysIncludeDescriptions = primary.entryDisplaysIncludeDescriptions || fallback.entryDisplaysIncludeDescriptions,
      phaseTimings = primary.phaseTimings ++ fallback.phaseTimings
    )

  private def mergeDisplayResolutions(
      iconResolution: EntryDisplayResolution,
      textResolution: EntryDisplayResolution
  ): EntryDisplayResolution =
    val keys = iconResolution.displaysByKey.keySet ++ textResolution.displaysByKey.keySet
    EntryDisplayResolution(
      keys.map { key =>
        val display =
          (iconResolution.displaysByKey.get(key), textResolution.displaysByKey.get(key)) match
            case (Some(iconDisplay), Some(textDisplay)) => mergeDisplays(iconDisplay, textDisplay)
            case (Some(iconDisplay), None)              => iconDisplay
            case (None, Some(textDisplay))              => textDisplay
            case (None, None)                           => iconResolution.displayForKey(key)
        key -> display
      }.toMap,
      (iconResolution.diagnostics ++ textResolution.diagnostics).distinct
    )

  private def mergeDisplays(iconDisplay: EntryDisplay, textDisplay: EntryDisplay): EntryDisplay =
    iconDisplay.copy(
      name = iconDisplay.name.orElse(textDisplay.name),
      description = iconDisplay.description.orElse(textDisplay.description),
      icon = iconDisplay.icon.orElse(textDisplay.icon),
      itemOrder = iconDisplay.itemOrder.orElse(textDisplay.itemOrder),
      plopCost = iconDisplay.plopCost.orElse(textDisplay.plopCost),
      worth = iconDisplay.worth.orElse(textDisplay.worth),
      catalogLotSize = iconDisplay.catalogLotSize.orElse(textDisplay.catalogLotSize),
      sourcePath = iconDisplay.sourcePath.orElse(textDisplay.sourcePath),
      sourceLoadOrder = iconDisplay.sourceLoadOrder.orElse(textDisplay.sourceLoadOrder),
      binding = iconDisplay.binding.copy(
        nameKey = iconDisplay.binding.nameKey.orElse(textDisplay.binding.nameKey),
        descriptionKey = iconDisplay.binding.descriptionKey.orElse(textDisplay.binding.descriptionKey),
        iconInstanceId = iconDisplay.binding.iconInstanceId.orElse(textDisplay.binding.iconInstanceId)
      ),
      blocked = iconDisplay.blocked || textDisplay.blocked,
      installed = iconDisplay.installed || textDisplay.installed,
      blockedReason = iconDisplay.blockedReason.orElse(textDisplay.blockedReason)
    )

  private def displayQualityScore(result: TargetAnalysisResult): Int =
    (if result.complete then 100 else 0) +
      (if result.entryDisplaysIncludeDescriptions then 10 else 0) +
      (if result.entryDisplaysIncludeIcons then 5 else 0) +
      (if result.entryDisplaysIncludeNames then 2 else 0)

object TargetAnalysisSessionCache:
  val Empty: TargetAnalysisSessionCache = TargetAnalysisSessionCache()

  def resultSatisfies(result: TargetAnalysisResult, requiredMode: TargetAnalysisDisplayMode): Boolean =
    result.complete &&
      (requiredMode match
        case TargetAnalysisDisplayMode.NamesOnly      => result.entryDisplaysIncludeNames
        case TargetAnalysisDisplayMode.TextOnly       => result.entryDisplaysIncludeDescriptions
        case TargetAnalysisDisplayMode.IconImagesOnly => result.entryDisplaysIncludeIcons
        case TargetAnalysisDisplayMode.IconsOnly      => result.entryDisplaysIncludeIcons
        case TargetAnalysisDisplayMode.WithIcons      => result.entryDisplaysIncludeIcons && result.entryDisplaysIncludeDescriptions
      )
