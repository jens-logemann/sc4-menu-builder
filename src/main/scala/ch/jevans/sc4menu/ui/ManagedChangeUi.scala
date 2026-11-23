package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeRemovalPreview, ManagedChangeScope, ManagedMenuOperation}
import ch.jevans.sc4menu.menu.MenuEntryRef

import javax.swing.{JFrame, JMenu, JMenuItem, JOptionPane}

object ManagedChangeUi:
  final case class RemovalOption(
      label: String,
      removal: ManagedChangeRemoval,
      affectedChanges: Int
  )

  val OrderedKinds: Vector[ManagedChangeKind] =
    ManagedChangeKind.values.toVector

  def kindMenuLabel(kind: ManagedChangeKind): String =
    kind match
      case ManagedChangeKind.Add            => I18n.text("managedChange.kind.add")
      case ManagedChangeKind.Copy           => I18n.text("managedChange.kind.copy")
      case ManagedChangeKind.Move           => I18n.text("managedChange.kind.move")
      case ManagedChangeKind.Remove         => I18n.text("managedChange.kind.remove")
      case ManagedChangeKind.Reorder        => I18n.text("managedChange.kind.reorder")
      case ManagedChangeKind.DerivedReorder => I18n.text("managedChange.kind.derivedReorder")
      case ManagedChangeKind.ResourceEdit   => I18n.text("managedChange.kind.resourceEdit")
      case ManagedChangeKind.ButtonCreate   => I18n.text("managedChange.kind.buttonCreate")
      case ManagedChangeKind.EntryAlias     => I18n.text("managedChange.kind.entryAlias")
      case ManagedChangeKind.ButtonMove     => I18n.text("managedChange.kind.buttonMove")
      case ManagedChangeKind.ButtonReorder  => I18n.text("managedChange.kind.buttonReorder")
      case ManagedChangeKind.Orphan         => I18n.text("managedChange.kind.orphan")

  def kindSetLabel(kinds: Set[ManagedChangeKind]): String =
    if kinds == ManagedChangeKind.All then I18n.text("managedChange.kind.all")
    else kinds.toVector.sortBy(_.ordinal).map(kindMenuLabel).mkString(", ")

  def dependentChangeLabel(kinds: Set[ManagedChangeKind]): String =
    if kinds.contains(ManagedChangeKind.ButtonCreate) then I18n.text("managedChange.dependent.containedChanges")
    else I18n.text("managedChange.dependent.derivedOrderSupport")

  def removalScopeMenu(
      label: String,
      scope: ManagedChangeScope,
      scopeLabel: String,
      previewRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview,
      onRemove: (ManagedChangeRemoval, String) => Unit
  ): Option[JMenuItem] =
    removalScopeMenuWithOptionHandler(
      label,
      scope,
      scopeLabel,
      previewRemoval,
      (option, label) => onRemove(option.removal, label)
    )

  def removalScopeMenuWithOptionHandler(
      label: String,
      scope: ManagedChangeScope,
      scopeLabel: String,
      previewRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview,
      onRemove: (RemovalOption, String) => Unit
  ): Option[JMenuItem] =
    val items = removalOptions(scope, previewRemoval)
    removalMenuItem(label, items, scopeLabel, onRemove)

  def removalEntriesMenu(
      label: String,
      entries: Vector[MenuEntryRef],
      scopeLabel: String,
      previewRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview,
      onRemove: (ManagedChangeRemoval, String) => Unit
  ): Option[JMenuItem] =
    val items = removalOptionsForEntries(entries, previewRemoval)
    removalMenuItem(label, items, scopeLabel, (option, label) => onRemove(option.removal, label))

  private def removalMenuItem(
      label: String,
      items: Vector[RemovalOption],
      scopeLabel: String,
      onRemove: (RemovalOption, String) => Unit
  ): Option[JMenuItem] =
    items match
      case Vector() =>
        None
      case Vector(option) =>
        Some(removalItem(option, I18n.text("managedChange.remove.option", option.label), scopeLabel, onRemove))
      case _ =>
        val menu = JMenu(label)
        val kindItems = items.filterNot(_.removal.kinds == ManagedChangeKind.All)
        val allItems = items.filter(_.removal.kinds == ManagedChangeKind.All)
        kindItems.foreach(option => menu.add(removalItem(option, option.label, scopeLabel, onRemove)))
        if allItems.nonEmpty then
          menu.addSeparator()
          allItems.foreach(option => menu.add(removalItem(option, option.label, scopeLabel, onRemove)))
        Some(menu)

  def removalOptions(
      scope: ManagedChangeScope,
      previewRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview
  ): Vector[RemovalOption] =
    val kindItems = OrderedKinds.flatMap { kind =>
      val removal = ManagedChangeRemoval(scope, Set(kind))
      val preview = previewRemoval(removal)
      Option.when(preview.matchingChanges > 0)(RemovalOption(removalLabel(kindMenuLabel(kind), preview, kind), removal, preview.affectedChanges))
    }
    val allRemoval = ManagedChangeRemoval(scope, ManagedChangeKind.All)
    val allPreview = previewRemoval(allRemoval)
    val allItems =
      if kindItems.size > 1 && allPreview.affectedChanges > 0 then
        Vector(RemovalOption(I18n.text("managedChange.allManagedChanges.count", allPreview.affectedChanges), allRemoval, allPreview.affectedChanges))
      else Vector.empty
    kindItems ++ allItems

  def removalOptionsForEntries(
      entries: Vector[MenuEntryRef],
      previewRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview
  ): Vector[RemovalOption] =
    val selectedEntries = distinctEntries(entries)
    if selectedEntries.isEmpty then Vector.empty
    else
      val scope = ManagedChangeScope.Entries(selectedEntries.toSet)
      val kindItems = OrderedKinds.flatMap { kind =>
        val perEntryPreviews = selectedEntries.map(entry => previewRemoval(ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(kind))))
        if perEntryPreviews.forall(_.matchingChanges > 0) then
          val removal = ManagedChangeRemoval(scope, Set(kind))
          val preview = previewRemoval(removal)
          Option.when(preview.matchingChanges > 0)(RemovalOption(removalLabel(kindMenuLabel(kind), preview, kind), removal, preview.affectedChanges))
        else None
      }
      val allPerEntryPreviews =
        selectedEntries.map(entry => previewRemoval(ManagedChangeRemoval(ManagedChangeScope.Entry(entry), ManagedChangeKind.All)))
      val allRemoval = ManagedChangeRemoval(scope, ManagedChangeKind.All)
      val allPreview = previewRemoval(allRemoval)
      val allItems =
        if allPerEntryPreviews.forall(_.matchingChanges > 0) && allPreview.affectedChanges > 0 then
          Vector(RemovalOption(I18n.text("managedChange.allManagedChanges.count", allPreview.affectedChanges), allRemoval, allPreview.affectedChanges))
        else Vector.empty
      kindItems ++ allItems

  private def removalItem(
      option: RemovalOption,
      label: String,
      scopeLabel: String,
      onRemove: (RemovalOption, String) => Unit
  ): JMenuItem =
    UiShortcuts.menuItem(
      label,
      None,
      enabled = true,
      tooltip = Some(
        HtmlTooltips.rich(
          title = option.label,
          paragraphs = Vector(
            I18n.text("managedChange.remove.tooltip.paragraph1"),
            I18n.text("managedChange.remove.tooltip.paragraph2")
          ),
          facts = Vector(
            I18n.text("managedChange.fact.scope") -> scopeLabel,
            I18n.text("managedChange.fact.affectedChanges") -> option.affectedChanges.toString
          )
        )
      )
    ) {
      onRemove(option, scopeLabel)
    }

  private def removalLabel(base: String, preview: ManagedChangeRemovalPreview, kind: ManagedChangeKind): String =
    if preview.dependentChanges > 0 then
      I18n.text("managedChange.removalLabel.withDependent", base, preview.matchingChanges, preview.dependentChanges, dependentChangeLabel(Set(kind)))
    else I18n.text("managedChange.removalLabel", base, preview.matchingChanges)

  private[sc4menu] def removalScopeLabel(
      scope: ManagedChangeScope,
      fallback: String,
      parentLabel: String => String
  ): String =
    scope match
      case ManagedChangeScope.Parent(parentId) =>
        parentLabel(parentId)
      case ManagedChangeScope.Menu(parentId, entries) if entries.nonEmpty && !isGenericSelectedMenuLabel(fallback) =>
        fallback
      case ManagedChangeScope.Menu(parentId, _) =>
        parentLabel(parentId)
      case ManagedChangeScope.Entry(entry) =>
        s"$fallback (${entry.targetTgi.display})"
      case ManagedChangeScope.Entries(entries) =>
        I18n.text("managedChange.scope.entries", fallback, entries.size)
      case ManagedChangeScope.MenuButton(button) =>
        s"$fallback (${button.entryTgi.display})"
      case ManagedChangeScope.ResourceTarget(target) =>
        s"$fallback (${target.displayLabel})"
      case ManagedChangeScope.WholeGame =>
        I18n.text("managedChange.scope.wholeGame")

  private def isGenericSelectedMenuLabel(label: String): Boolean =
    label == I18n.text("entryEdit.scope.selectedMenu")

  private def distinctEntries(entries: Vector[MenuEntryRef]): Vector[MenuEntryRef] =
    entries.foldLeft(Vector.empty[MenuEntryRef]) { (distinct, entry) =>
      if distinct.exists(ManagedMenuOperation.sameEntry(_, entry)) then distinct else distinct :+ entry
    }

object ManagedChangeRemovalDialog:
  def confirm(owner: JFrame, removal: ManagedChangeRemoval, scopeLabel: String, preview: ManagedChangeRemovalPreview): Boolean =
    val message = confirmationMessage(removal, scopeLabel, preview)
    JOptionPane.showConfirmDialog(
      owner,
      message,
      I18n.text("managedChange.confirm.title"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    ) == JOptionPane.OK_OPTION

  private[sc4menu] def confirmationMessage(removal: ManagedChangeRemoval, scopeLabel: String, preview: ManagedChangeRemovalPreview): String =
    val dependentLine =
      if preview.dependentChanges > 0 then s"\n${I18n.text("managedChange.confirm.dependentLine", ManagedChangeUi.dependentChangeLabel(removal.kinds), preview.dependentChanges)}"
      else ""
    val removalSummary = I18n.text(
      "managedChange.confirm.message",
      preview.matchingChanges,
      scopeLabel,
      ManagedChangeUi.kindSetLabel(removal.kinds),
      preview.matchingChanges,
      dependentLine
    )
    s"$removalSummary\n\n${I18n.text("managedChange.remove.tooltip.paragraph2")}"
