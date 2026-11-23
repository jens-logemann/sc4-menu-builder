package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{
  CatalogLotSize,
  DraftAssignmentState,
  DraftMenuAssignment,
  EntryDisplay,
  EntryBlockedReason,
  MenuDisplayOrdering,
  MenuEntryAssignment,
  MenuEntrySourceOrder,
  PatchedItemKind,
  VanillaMenuEntry
}
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.model.{Hex, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayTextField}
import ch.jevans.sc4menu.scan.PluginFileState

import java.awt.{Color, Component}
import java.nio.file.Path
import javax.swing.{BorderFactory, Icon, JLabel, JTable}
import javax.swing.table.DefaultTableCellRenderer

final case class EntryTableRow(
    entryLabel: String,
    description: Option[String],
    icon: Option[ImageResourceSnapshot],
    itemOrder: Option[Int],
    installed: Option[Boolean],
    menuLabel: String,
    parentId: String,
    targetTgi: TgiKey,
    displayBinding: Option[DisplayResourceBinding] = None,
    itemKind: PatchedItemKind,
    kindLabel: String,
    sourceLabel: String,
    sourcePath: Option[Path] = None,
    exemplarSourcePath: Option[Path] = None,
    overwritten: Boolean,
    blocked: Boolean,
    sourceLoadOrder: Option[(Int, Int)],
    patchSourceOrder: Option[MenuEntrySourceOrder],
    nativeTieOrder: Option[Long],
    plopCost: Option[Long],
    worth: Option[Long],
    catalogLotSize: Option[CatalogLotSize],
    patchAssignment: Option[MenuEntryAssignment],
    vanillaEntry: Option[VanillaMenuEntry],
    draftAssignment: Option[DraftMenuAssignment] = None,
    manualDraftOrderHint: Option[Int] = None,
    manualDraftOrderChanged: Boolean = false,
    draftSourcePlaceholder: Boolean = false,
    relatedFloraTargets: Vector[TgiKey] = Vector.empty,
    relatedFloraHiddenRows: Int = 0,
    menuEditable: Boolean = true,
    menuEditBlockReason: Option[String] = None,
    displayResourceEdit: Option[ManagedDisplayResourceEdit] = None,
    managedOutputState: Option[ManagedOutputResidueState] = None,
    locationReviewState: EntryLocationReviewState = EntryLocationReviewState.NeedsReview,
    menuRelationship: EntryMenuRelationship = EntryMenuRelationship(),
    blockedReason: Option[EntryBlockedReason] = None
):
  def resourceBinding: DisplayResourceBinding =
    displayBinding.getOrElse(DisplayResourceBinding(targetTgi))

  def hasDisplayResourceEdit: Boolean =
    displayResourceEdit.nonEmpty

  lazy val displayLabel: String =
    textEdit(DisplayTextField.Name).getOrElse(entryLabel)

  lazy val displayDescription: Option[String] =
    textEdit(DisplayTextField.Description).orElse(description)

  lazy val displayIcon: Option[ImageResourceSnapshot] =
    EntryResourceEditSupport
      .iconBytes(displayResourceEdit)
      .flatMap(EntryResourceEditSupport.imageSnapshot(this, _))
      .orElse(icon)

  lazy val sourceLabelForDisplay: String =
    val base = if staleManagedOutput then EntryTableRow.appendSourceTag(sourceLabel, "stale output") else sourceLabel
    val installedBase =
      if installed.contains(false) then EntryTableRow.appendSourceTag(base, I18n.text("common.notInstalled").toLowerCase(I18n.language.locale))
      else base
    val reviewBase =
      if !locationReviewRelevant then installedBase
      else
        locationReviewState match
          case EntryLocationReviewState.Reviewed    => EntryTableRow.appendSourceTag(installedBase, "reviewed")
          case EntryLocationReviewState.NeedsReview => EntryTableRow.appendSourceTag(installedBase, "needs review")
    displayResourceEdit match
      case Some(edit) => EntryTableRow.appendSourceTag(reviewBase, displayResourceEditSummary(edit))
      case None       => reviewBase

  lazy val staleManagedOutput: Boolean =
    managedOutputState.contains(ManagedOutputResidueState.StaleOutput)

  lazy val hasManagedState: Boolean =
    draftAssignment.exists(_.state != DraftAssignmentState.Existing) ||
      manualDraftOrderChanged ||
      displayResourceEdit.nonEmpty ||
      managedOutputState.nonEmpty

  private def displayResourceEditSummary(edit: ManagedDisplayResourceEdit): String =
    val labels =
      edit.fieldLabels.map {
        case "name"        => "display name"
        case "description" => "display description"
        case "icon"        => "display icon"
        case other         => s"display $other"
      }
    if labels.isEmpty then "display edit" else labels.mkString(", ")

  @transient @volatile private var preparedIconValue: AnyRef = EntryTableRow.IconNotPrepared

  def iconValueIfPrepared: AnyRef =
    EntryTableRow.preparedIconValueOrNull(preparedIconValue)

  def isDisplayIconPrepared: Boolean =
    !(preparedIconValue eq EntryTableRow.IconNotPrepared)

  def iconValue: AnyRef =
    preparedDisplayIconValue()

  def prepareDisplayIcon(): Boolean =
    iconValue != null

  private def preparedDisplayIconValue(): AnyRef =
    val existing = preparedIconValue
    if !(existing eq EntryTableRow.IconNotPrepared) then EntryTableRow.preparedIconValueOrNull(existing)
    else
      this.synchronized {
        val current = preparedIconValue
        if !(current eq EntryTableRow.IconNotPrepared) then EntryTableRow.preparedIconValueOrNull(current)
        else
          val decoded = displayIcon.flatMap(Sc4IconFactory.icon(_, EntryNameRenderer.IconSize)).orNull
          preparedIconValue =
            if decoded == null then EntryTableRow.IconMissing
            else decoded
          decoded
      }

  def withDisplay(display: EntryDisplay): EntryTableRow =
    copy(
      entryLabel = display.name.getOrElse(entryLabel),
      description = display.description.orElse(description),
      icon = display.icon.orElse(icon),
      itemOrder = display.itemOrder.orElse(itemOrder),
      installed = Some(display.installed),
      displayBinding = Some(display.binding),
      blocked = blocked || display.blocked,
      blockedReason = display.blockedReason.orElse(blockedReason),
      sourcePath = display.sourcePath.orElse(sourcePath),
      exemplarSourcePath = display.sourcePath.orElse(exemplarSourcePath),
      sourceLoadOrder = display.sourceLoadOrder.orElse(sourceLoadOrder),
      plopCost = display.plopCost.orElse(plopCost),
      worth = display.worth.orElse(worth),
      catalogLotSize = display.catalogLotSize.orElse(catalogLotSize)
    )

  def installStatusLabel: String =
    installed match
      case Some(true)  => "installed"
      case Some(false) => "not installed"
      case None        => "not analyzed"

  def iconSummary: String =
    iconResourceSummary(icon)

  def displayIconSummary: String =
    iconResourceSummary(displayIcon)

  private def iconResourceSummary(resource: Option[ImageResourceSnapshot]): String =
    resource match
      case None => "not resolved"
      case Some(resource) =>
        val dimensions = (resource.width, resource.height) match
          case (Some(width), Some(height)) => s", ${width}x$height"
          case _                           => ""
        s"${resource.kind} ${resource.entryTgi.display}$dimensions"

  def itemOrderLabel: String =
    itemOrder.map(Hex.u32).getOrElse(s"default ${MenuDisplayOrdering.itemOrderDisplayDefault(itemKind)}")

  def catalogLotSizeLabel: String =
    catalogLotSize.map(size => s"${size.width}x${size.depth}").getOrElse("not linked")

  def plopCostLabel: String =
    plopCost.map(_.toString).getOrElse("not set")

  def worthLabel: String =
    worth.map(_.toString).getOrElse("not set")

  def visibilityLabel: String =
    if blocked then
      blockedReason
        .orElse(vanillaEntry.flatMap(_.blockedReason))
        .map(EntryBlockedReason.label)
        .getOrElse("blocked by effective lot binding")
    else if overwritten then "overridden by later load-order entry"
    else "effective"

  lazy val searchText: String =
    Vector(
      entryLabel,
      displayLabel,
      description.getOrElse(""),
      displayDescription.getOrElse(""),
      itemOrderLabel,
      catalogLotSizeLabel,
      menuLabel,
      kindLabel,
      sourceLabel,
      sourceLabelForDisplay,
      if overwritten then "overridden" else "",
      if blocked then "blocked" else "",
      locationReviewState.label,
      installStatusLabel,
      plopCostLabel,
      worthLabel,
      targetTgi.display,
      parentId,
      relatedFloraTargets.map(_.display).mkString(" "),
      menuEditBlockReason.getOrElse(""),
      menuRelationship.searchText,
      draftAssignment.map(_.state.toString).getOrElse(""),
      if hasDisplayResourceEdit then "display edit" else "",
      displayResourceEdit.map(_.fieldLabels.mkString(" ")).getOrElse(""),
      displayResourceEdit.map(_.edits.map(EntryTableRow.displayEditSearchText).mkString(" ")).getOrElse(""),
      patchAssignment.flatMap(MenuEntryUiKeys.realPatchFile).map(_.toString).getOrElse(""),
      patchAssignment.map(_.patchTgi.display).getOrElse(""),
      vanillaEntry.map(_.sourceFile.toString).getOrElse(""),
      vanillaEntry.map(_.placement.sourceValue).getOrElse(""),
      sourcePath.map(_.toString).getOrElse(""),
      exemplarSourcePath.map(_.toString).getOrElse("")
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

  def sourceGroupingPath: Option[Path] =
    exemplarSourcePath.orElse(sourcePath)

  lazy val menuSortKey: MenuDisplayOrdering.EntrySortKey =
    MenuDisplayOrdering.entrySortKey(
      itemKind,
      itemOrder,
      plopCost,
      sourceLoadOrder,
      patchSourceOrder,
      nativeTieOrder,
      targetTgi,
      entryLabel
    )

  lazy val draftOrderHint: Option[Int] =
    draftAssignment.flatMap(_.orderHint).orElse(manualDraftOrderHint)

  def draftStateLabel: Option[String] =
    draftAssignment.map(_.state match
      case DraftAssignmentState.Existing => "existing submenu assignment"
      case DraftAssignmentState.Added    => "draft add"
      case DraftAssignmentState.Moved    => "draft move"
      case DraftAssignmentState.CopiedSource => "draft copy source"
      case DraftAssignmentState.CopiedTarget => "draft copy target"
      case DraftAssignmentState.Removed  => "draft remove"
    ).orElse(Option.when(manualDraftOrderChanged)("draft order"))

  def isMovedOutPlaceholder: Boolean =
    draftSourcePlaceholder && draftAssignment.exists(_.state == DraftAssignmentState.Moved)

  def isRemovedPlaceholder: Boolean =
    draftSourcePlaceholder && draftAssignment.exists(_.state == DraftAssignmentState.Removed)

  def locationReviewRelevant: Boolean =
    !isMovedOutPlaceholder && !isRemovedPlaceholder

  def autoReviewedDraftPlacement: Boolean =
    !draftSourcePlaceholder &&
      draftAssignment.exists(assignment =>
        assignment.state == DraftAssignmentState.Added ||
          assignment.state == DraftAssignmentState.Moved ||
          assignment.state == DraftAssignmentState.CopiedTarget
      )

  def canRemoveExplicitMenuAssignment: Boolean =
    menuEditable && patchAssignment.nonEmpty

  lazy val tooltipHtml: String =
    EntryTableRow.tooltipHtml(this)

  private def textEdit(field: DisplayTextField): Option[String] =
    displayResourceEdit.toVector
      .flatMap(_.edits.collect { case DisplayResourceEdit.Text(candidate, value) if candidate == field => value })
      .lastOption

object EntryTableRow:
  private[ui] val IconNotPrepared: AnyRef = new Object
  private[ui] val IconMissing: AnyRef = new Object
  private val DraftOrderTag = "draft order"

  private[ui] def preparedIconValueOrNull(value: AnyRef): AnyRef =
    if (value eq IconNotPrepared) || (value eq IconMissing) then null else value

  def tooltipHtml(row: EntryTableRow): String =
    val description = row.displayDescription.filter(_.trim.nonEmpty)
    val notes =
      Vector(
        Option.when(description.isEmpty)(I18n.text("entries.tooltip.note.descriptionUnavailable")),
        row.draftStateLabel.map(state => I18n.text("entries.tooltip.note.draftState", state)),
        Option.when(row.installed.contains(false))(I18n.text("entries.tooltip.note.targetNotInstalled")),
        Option.when(row.locationReviewState == EntryLocationReviewState.NeedsReview)(
          I18n.text("entries.tooltip.note.locationNeedsReview")
        ),
        Option.when(row.hasDisplayResourceEdit)(I18n.text("entries.tooltip.note.displayResourceEdit")),
        Option.when(row.relatedFloraTargets.nonEmpty)(
          I18n.text("entries.tooltip.note.floraClickCycle", row.relatedFloraTargets.size + 1)
        ),
        row.menuEditBlockReason.map(reason => I18n.text("entries.tooltip.note.editingNote", reason))
      ).flatten
    HtmlTooltips.rich(
      title = row.displayLabel,
      description = description,
      facts = DetailFacts.entryTooltipFacts(row),
      labeledLists = DetailFacts.entryTooltipLists(row),
      notes = notes
    )

  def appendSourceTag(sourceLabel: String, tag: String): String =
    val trimmed = sourceLabel.trim
    if trimmed.endsWith(")") && trimmed.contains("(") then
      val open = trimmed.lastIndexOf('(')
      s"${trimmed.take(open + 1)}${trimmed.substring(open + 1, trimmed.length - 1)}, $tag)"
    else s"$trimmed ($tag)"

  private def displayEditSearchText(edit: DisplayResourceEdit): String =
    edit match
      case DisplayResourceEdit.Text(field, value) => s"${field.toString} $value"
      case DisplayResourceEdit.IconPng(bytes)     => s"display icon png ${bytes.size} bytes"

  def stripDraftOrderTag(sourceLabel: String): String =
    sourceLabel
      .replace(s" ($DraftOrderTag)", "")
      .replace(s"($DraftOrderTag, ", "(")
      .replace(s", $DraftOrderTag)", ")")

  def patch(
      entryLabel: String,
      description: Option[String],
      icon: Option[ImageResourceSnapshot],
      itemOrder: Option[Int],
      installed: Option[Boolean],
      sourceLoadOrder: Option[(Int, Int)],
      nativeTieOrder: Option[Long],
      plopCost: Option[Long],
      worth: Option[Long],
      catalogLotSize: Option[CatalogLotSize],
      displayBinding: Option[DisplayResourceBinding] = None,
      menuLabel: String,
      assignment: MenuEntryAssignment,
      blocked: Boolean = false,
      relatedFloraTargets: Vector[TgiKey] = Vector.empty,
      relatedFloraHiddenRows: Int = 0,
      menuEditable: Boolean = true,
      menuEditBlockReason: Option[String] = None,
      sourcePath: Option[Path] = None,
      exemplarSourcePath: Option[Path] = None,
      managedOutputState: Option[ManagedOutputResidueState] = None,
      displayResourceEdit: Option[ManagedDisplayResourceEdit] = None,
      menuRelationship: EntryMenuRelationship = EntryMenuRelationship(),
      blockedReason: Option[EntryBlockedReason] = None
  ): EntryTableRow =
    EntryTableRow(
      entryLabel = entryLabel,
      description = description,
      icon = icon,
      itemOrder = itemOrder,
      installed = installed,
      menuLabel = menuLabel,
      parentId = assignment.parentId,
      targetTgi = assignment.targetTgi,
      displayBinding = displayBinding,
      itemKind = assignment.itemKind,
      kindLabel = assignment.itemKind.toString,
      sourceLabel = if blocked then "submenu patch (blocked)" else "submenu patch",
      sourcePath = sourcePath.orElse(MenuEntryUiKeys.realPatchFile(assignment)),
      exemplarSourcePath = exemplarSourcePath.orElse(sourcePath),
      overwritten = false,
      blocked = blocked,
      sourceLoadOrder = sourceLoadOrder,
      patchSourceOrder = Some(assignment.sourceOrder),
      nativeTieOrder = nativeTieOrder,
      plopCost = plopCost,
      worth = worth,
      catalogLotSize = catalogLotSize,
      patchAssignment = Some(assignment),
      vanillaEntry = None,
      draftAssignment = None,
      manualDraftOrderHint = None,
      manualDraftOrderChanged = false,
      draftSourcePlaceholder = false,
      relatedFloraTargets = relatedFloraTargets,
      relatedFloraHiddenRows = relatedFloraHiddenRows,
      menuEditable = menuEditable,
      menuEditBlockReason = menuEditBlockReason,
      displayResourceEdit = displayResourceEdit,
      managedOutputState = managedOutputState,
      menuRelationship = menuRelationship,
      blockedReason = blockedReason
    )

  def draft(
      entryLabel: String,
      description: Option[String],
      icon: Option[ImageResourceSnapshot],
      itemOrder: Option[Int],
      installed: Option[Boolean],
      sourceLoadOrder: Option[(Int, Int)],
      nativeTieOrder: Option[Long],
      plopCost: Option[Long],
      worth: Option[Long],
      catalogLotSize: Option[CatalogLotSize],
      displayBinding: Option[DisplayResourceBinding] = None,
      menuLabel: String,
      assignment: MenuEntryAssignment,
      draftAssignment: DraftMenuAssignment,
      blocked: Boolean = false,
      relatedFloraTargets: Vector[TgiKey] = Vector.empty,
      relatedFloraHiddenRows: Int = 0,
      menuEditable: Boolean = true,
      menuEditBlockReason: Option[String] = None,
      sourcePath: Option[Path] = None,
      exemplarSourcePath: Option[Path] = None,
      managedOutputState: Option[ManagedOutputResidueState] = None,
      displayResourceEdit: Option[ManagedDisplayResourceEdit] = None,
      menuRelationship: EntryMenuRelationship = EntryMenuRelationship(),
      blockedReason: Option[EntryBlockedReason] = None
  ): EntryTableRow =
    val sourceBase = draftAssignment.state match
      case DraftAssignmentState.Existing => "submenu patch"
      case DraftAssignmentState.Added    => "draft add"
      case DraftAssignmentState.Moved    => "draft move"
      case DraftAssignmentState.CopiedSource => "draft copy source"
      case DraftAssignmentState.CopiedTarget => "draft copy target"
      case DraftAssignmentState.Removed  => "draft remove"
    val sourceLabel =
      Vector(
        Some(sourceBase),
        Option.when(blocked)("blocked"),
        Option.when(draftAssignment.orderChanged)("draft order")
      ).flatten match
        case base +: suffixes if suffixes.nonEmpty => s"$base (${suffixes.mkString(", ")})"
        case values                                => values.headOption.getOrElse(sourceBase)
    EntryTableRow(
      entryLabel = entryLabel,
      description = description,
      icon = icon,
      itemOrder = itemOrder,
      installed = installed,
      menuLabel = menuLabel,
      parentId = assignment.parentId,
      targetTgi = assignment.targetTgi,
      displayBinding = displayBinding,
      itemKind = assignment.itemKind,
      kindLabel = assignment.itemKind.toString,
      sourceLabel = sourceLabel,
      sourcePath = sourcePath.orElse(MenuEntryUiKeys.realPatchFile(assignment)),
      exemplarSourcePath = exemplarSourcePath.orElse(sourcePath),
      overwritten = false,
      blocked = blocked,
      sourceLoadOrder = sourceLoadOrder,
      patchSourceOrder = Some(assignment.sourceOrder),
      nativeTieOrder = nativeTieOrder,
      plopCost = plopCost,
      worth = worth,
      catalogLotSize = catalogLotSize,
      patchAssignment = Some(assignment),
      vanillaEntry = None,
      draftAssignment = Some(draftAssignment),
      manualDraftOrderHint = None,
      manualDraftOrderChanged = false,
      draftSourcePlaceholder = false,
      relatedFloraTargets = relatedFloraTargets,
      relatedFloraHiddenRows = relatedFloraHiddenRows,
      menuEditable = menuEditable,
      menuEditBlockReason = menuEditBlockReason,
      displayResourceEdit = displayResourceEdit,
      managedOutputState = managedOutputState,
      menuRelationship = menuRelationship,
      blockedReason = blockedReason
    )

  def vanilla(
      entryLabel: String,
      description: Option[String],
      icon: Option[ImageResourceSnapshot],
      itemOrder: Option[Int],
      installed: Option[Boolean],
      sourceLoadOrder: Option[(Int, Int)],
      nativeTieOrder: Option[Long],
      plopCost: Option[Long],
      worth: Option[Long],
      catalogLotSize: Option[CatalogLotSize],
      displayBinding: Option[DisplayResourceBinding] = None,
      menuLabel: String,
      entry: VanillaMenuEntry,
      overwritten: Boolean = false,
      blocked: Boolean = false,
      manualDraftOrderHint: Option[Int] = None,
      manualDraftOrderChanged: Boolean = false,
      relatedFloraTargets: Vector[TgiKey] = Vector.empty,
      relatedFloraHiddenRows: Int = 0,
      menuEditable: Boolean = true,
      menuEditBlockReason: Option[String] = None,
      sourcePath: Option[Path] = None,
      exemplarSourcePath: Option[Path] = None,
      displayResourceEdit: Option[ManagedDisplayResourceEdit] = None,
      menuRelationship: EntryMenuRelationship = EntryMenuRelationship(),
      blockedReason: Option[EntryBlockedReason] = None
  ): EntryTableRow =
    val sourceBase =
      if entry.sourceState == PluginFileState.Disabled then s"${entry.sourceLabel} (disabled)"
      else entry.sourceLabel
    val source =
      if blocked then s"$sourceBase (blocked)"
      else if overwritten then s"$sourceBase (overridden)"
      else sourceBase
    val sourceLabel =
      if manualDraftOrderChanged then s"$source (draft order)"
      else source
    EntryTableRow(
      entryLabel = entryLabel,
      description = description,
      icon = icon,
      itemOrder = itemOrder,
      installed = installed,
      menuLabel = menuLabel,
      parentId = entry.parentId,
      targetTgi = entry.targetTgi,
      displayBinding = displayBinding,
      itemKind = entry.itemKind,
      kindLabel = entry.itemKind.toString,
      sourceLabel = sourceLabel,
      sourcePath = sourcePath.orElse(Some(entry.sourceFile)),
      exemplarSourcePath = exemplarSourcePath.orElse(sourcePath).orElse(Some(entry.sourceFile)),
      overwritten = overwritten,
      blocked = blocked,
      sourceLoadOrder = sourceLoadOrder,
      patchSourceOrder = None,
      nativeTieOrder = nativeTieOrder,
      plopCost = plopCost,
      worth = worth,
      catalogLotSize = catalogLotSize,
      patchAssignment = None,
      vanillaEntry = Some(entry),
      draftAssignment = None,
      manualDraftOrderHint = manualDraftOrderHint,
      manualDraftOrderChanged = manualDraftOrderChanged,
      draftSourcePlaceholder = false,
      relatedFloraTargets = relatedFloraTargets,
      relatedFloraHiddenRows = relatedFloraHiddenRows,
      menuEditable = menuEditable,
      menuEditBlockReason = menuEditBlockReason,
      displayResourceEdit = displayResourceEdit,
      menuRelationship = menuRelationship,
      blockedReason = blockedReason.orElse(entry.blockedReason)
    )

enum EntryLocationReviewState(val label: String):
  case Reviewed extends EntryLocationReviewState("reviewed")
  case NeedsReview extends EntryLocationReviewState("needs review")

object EntryNameRenderer extends DefaultTableCellRenderer:
  val IconSize = 32
  val DecodeIconsOnRenderProperty = "ch.jevans.sc4menu.entries.decodeIconsOnRender"
  private val emptyEntryIcon = EmptyIcon(IconSize, IconSize)
  private val editedForeground = Color(0x8f899a)
  private val displayEditForeground = Color(0xc69dff)
  private val staleOutputForeground = Color(0xffd166)

  def setDecodeIconsOnRender(table: JTable, enabled: Boolean): Unit =
    table.putClientProperty(DecodeIconsOnRenderProperty, java.lang.Boolean.valueOf(enabled))

  def decodeIconsOnRender(table: JTable): Boolean =
    table.getClientProperty(DecodeIconsOnRenderProperty) match
      case value: java.lang.Boolean => value.booleanValue()
      case _                        => true

  override def getTableCellRendererComponent(
      table: JTable,
      value: Any,
      isSelected: Boolean,
      hasFocus: Boolean,
      row: Int,
      column: Int
  ): Component =
    val component =
      super.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column).asInstanceOf[JLabel]
    value match
      case entry: EntryTableRow =>
        component.setText(entry.displayLabel)
        val iconValue =
          if EntryNameRenderer.decodeIconsOnRender(table) then entry.iconValue
          else entry.iconValueIfPrepared
        component.setIcon(Option(iconValue).collect { case icon: Icon => icon }.getOrElse(emptyEntryIcon))
        component.setFont(table.getFont)
        val foreground =
          if isSelected then table.getSelectionForeground
          else if entry.isMovedOutPlaceholder || entry.isRemovedPlaceholder then editedForeground
          else if entry.staleManagedOutput then staleOutputForeground
          else if entry.hasDisplayResourceEdit then displayEditForeground
          else table.getForeground
        component.setForeground(foreground)
        component.setToolTipText(entry.tooltipHtml)
        if entry.staleManagedOutput then
          component.setFont(RowFontStyles.italic(component.getFont))
        if entry.isRemovedPlaceholder then
          component.setFont(RowFontStyles.strikeThrough(component.getFont))
      case other =>
        component.setText(String.valueOf(other))
        component.setIcon(emptyEntryIcon)
        component.setFont(table.getFont)
        component.setForeground(if isSelected then table.getSelectionForeground else table.getForeground)
        component.setToolTipText(null)
    component.setIconTextGap(10)
    component.setBorder(BorderFactory.createEmptyBorder(2, 8, 2, 8))
    component

object EntryTableColumnSupport:
  def configure(table: JTable): Unit =
    val columns = table.getColumnModel
    if columns.getColumnCount >= 3 then
      columns.getColumn(0).setPreferredWidth(420)
      columns.getColumn(0).setCellRenderer(EntryNameRenderer)
      columns.getColumn(1).setPreferredWidth(90)
      columns.getColumn(1).setMaxWidth(140)
      columns.getColumn(2).setPreferredWidth(150)
      UiTableSupport.installHeaderTooltips(
        table,
        Vector(
          HtmlTooltips.simple(I18n.text("entries.table.column.entry"), I18n.text("entries.table.column.entry.tooltip")),
          HtmlTooltips.simple(I18n.text("entries.table.column.kind"), I18n.text("entries.table.column.kind.tooltip")),
          HtmlTooltips.simple(I18n.text("entries.table.column.source"), I18n.text("entries.table.column.source.tooltip"))
        )
      )
