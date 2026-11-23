package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

object DetailTextGuidance:
  def EditAndMoveHint: String =
    I18n.text("details.guidance.editAndMove")

  def insertAfterTitle(details: String, fallbackTitle: String, guidance: String): String =
    val lines = normalizedLines(details)
    if lines.nonEmpty && lines.head.trim.nonEmpty then
      (Vector(lines.head, guidance) ++ lines.tail).mkString(System.lineSeparator())
    else Vector(fallbackTitle, guidance).mkString(System.lineSeparator())

  def removeEditAndMoveHint(details: String): String =
    normalizedLines(details).filterNot(_.trim == EditAndMoveHint).mkString(System.lineSeparator())

  def noPatchSourceSelected: String =
    (Vector(
      I18n.text("details.empty.patchSource.title"),
      I18n.text("details.empty.patchSource.text"),
    ) ++ usefulActions(
      I18n.text("details.empty.patchSource.action.search"),
      I18n.text("details.empty.patchSource.action.context")
    )).mkString(System.lineSeparator())

  def noTargetReferenceSelected: String =
    (Vector(
      I18n.text("details.empty.targetReference.title"),
      I18n.text("details.empty.targetReference.text"),
    ) ++ usefulActions(
      I18n.text("details.empty.targetReference.action.refresh"),
      I18n.text("details.empty.targetReference.action.context")
    )).mkString(System.lineSeparator())

  def noExportRowSelected(healthLines: Vector[String]): Vector[String] =
    Vector(
      I18n.text("details.empty.export.title"),
      I18n.text("details.empty.export.text"),
    ) ++ usefulActions(
      I18n.text("details.empty.export.action.filters"),
      I18n.text("details.empty.export.action.context")
    ) ++
      Option.when(healthLines.nonEmpty)("").toVector ++ healthLines

  def usefulActions(actions: String*): Vector[String] =
    Vector("", I18n.text("details.section.usefulActions")) ++ actions.toVector.map(action => s"- ${withoutExistingBullet(action)}")

  def menuNode(label: String, parentId: Option[String]): String =
    val locationLines =
      parentId match
        case Some(id) => Vector("", I18n.text("details.section.locationAndSource"), I18n.text("details.fact.menuId", id))
        case None     => Vector.empty
    (Vector(
      label,
      I18n.text("details.menuNode.guidance")
    ) ++ locationLines ++ Vector(
      "",
      I18n.text("details.section.notes"),
      I18n.text("details.menuNode.note.topLevelDrop")
    )).mkString(System.lineSeparator())

  private def normalizedLines(text: String): Vector[String] =
    text.replace("\r\n", "\n").replace('\r', '\n').split("\n", -1).toVector

  private def withoutExistingBullet(text: String): String =
    val trimmed = text.trim
    Vector("- ", "– ", "— ", "• ")
      .find(trimmed.startsWith)
      .map(prefix => trimmed.drop(prefix.length).trim)
      .getOrElse(trimmed)
end DetailTextGuidance
