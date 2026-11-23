package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuExportWriteFailure, MenuExportWriteIssue, PatchedItemKind}

object ExportWriteFailureDetailsText:
  private val MaxAffectedRows = 16

  def render(
      failure: MenuExportWriteFailure,
      entryLabel: MenuEntryRef => String,
      parentLabel: String => String,
      repairAvailable: Boolean = false
  ): String =
    val multipleParents = failure.issues.collect {
      case issue @ MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(_, _) => issue
    }
    if multipleParents.nonEmpty && multipleParents.size == failure.issues.size && failure.ioMessage.isEmpty then
      renderMultipleItemParents(multipleParents, entryLabel, parentLabel, repairAvailable)
    else renderGeneric(failure)

  private def renderMultipleItemParents(
      issues: Vector[MenuExportWriteIssue],
      entryLabel: MenuEntryRef => String,
      parentLabel: String => String,
      repairAvailable: Boolean
  ): String =
    val affectedKind = affectedKindLabel(issues)
    val rows = issues.take(MaxAffectedRows).map(issue => affectedEntryLine(issue, entryLabel, parentLabel))
    val more = Option.when(issues.size > MaxAffectedRows)(
      "- " + I18n.text("exportWrite.failure.multipleParents.more", issues.size - MaxAffectedRows)
    )
    (
      Vector(
        I18n.text("exportWrite.failure.multipleParents.title", affectedKind),
        "",
        I18n.text("exportWrite.failure.multipleParents.summary"),
        if repairAvailable then I18n.text("exportWrite.failure.multipleParents.actionWithRepair")
        else I18n.text("exportWrite.failure.multipleParents.action"),
        "",
        I18n.text("exportWrite.failure.multipleParents.affected")
      ) ++ rows ++ more.toVector ++
        Vector(
          "",
          I18n.text("exportWrite.failure.technicalDetails"),
          "- " + I18n.text("exportWrite.failure.multipleParents.technical")
        )
    ).mkString(System.lineSeparator())

  private def affectedEntryLine(
      issue: MenuExportWriteIssue,
      entryLabel: MenuEntryRef => String,
      parentLabel: String => String
  ): String =
    issue match
      case MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, parentIds) =>
        val item = entryLabel(key.entry)
        val menus = parentIds.map(labelForParent(_, parentLabel)).mkString("; ")
        "- " + I18n.text("exportWrite.failure.multipleParents.entry", item, menus)
      case _ =>
        "- " + issue.message

  private def labelForParent(parentId: String, parentLabel: String => String): String =
    val label = MenuLabelText.withoutTrailingButtonId(parentLabel(parentId)).trim
    if label.nonEmpty && label != parentId then label else parentId

  private def affectedKindLabel(issues: Vector[MenuExportWriteIssue]): String =
    val kinds = issues.collect {
      case MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, _) => key.itemKind
    }.distinct
    kinds match
      case Vector(PatchedItemKind.Flora)   => I18n.text("exportWrite.failure.multipleParents.kind.flora")
      case Vector(PatchedItemKind.Network) => I18n.text("exportWrite.failure.multipleParents.kind.network")
      case _                               => I18n.text("exportWrite.failure.multipleParents.kind.items")

  private def renderGeneric(failure: MenuExportWriteFailure): String =
    (
      Vector(
        I18n.text("exportWrite.failure.generic.title"),
        "",
        I18n.text("exportWrite.failure.generic.action"),
        "",
        I18n.text("exportWrite.failure.technicalDetails")
      ) ++ failure.messages.map("- " + _)
    ).mkString(System.lineSeparator())
end ExportWriteFailureDetailsText
