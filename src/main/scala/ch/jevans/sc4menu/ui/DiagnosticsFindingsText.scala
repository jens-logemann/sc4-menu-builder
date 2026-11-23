package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, OrphanedMenuEntry}

object DiagnosticsFindingsText:
  def duplicateLines(
      duplicates: Iterable[(String, Vector[LocatedSubmenuButton])],
      labelFor: LocatedSubmenuButton => String,
      limit: Int = 25
  ): Vector[String] =
    duplicates.toVector
      .sortBy(_._1)
      .take(limit)
      .flatMap { case (id, buttons) =>
        val label = menuNameWithHex(buttons.lastOption.map(labelFor).getOrElse(id), Some(id))
        I18n.text("diagnostics.findings.duplicateLine", label) +:
          buttons.map(button => sourceFileLine(button.relativePath))
      }

  def orphanLines(
      orphans: Iterable[OrphanedMenuEntry],
      labelFor: LocatedSubmenuButton => String,
      limit: Int = 25
  ): Vector[String] =
    orphans.toVector
      .take(limit)
      .flatMap { orphan =>
        val label = menuNameWithHex(labelFor(orphan.button), orphan.buttonId)
        Vector(
          I18n.text("diagnostics.findings.orphanLine", label, orphan.missingParentId),
          sourceFileLine(orphan.relativePath)
        )
      }

  private def sourceFileLine(path: java.nio.file.Path): String =
    I18n.text("diagnostics.findings.sourceFileLine", path)

  private def menuNameWithHex(label: String, id: Option[String]): String =
    val clean = MenuLabelText.withoutTrailingButtonId(label).trim
    id match
      case Some(hex) if clean.nonEmpty && !clean.equalsIgnoreCase(hex) =>
        s"$clean ($hex)"
      case Some(hex) =>
        hex
      case None =>
        if clean.nonEmpty then clean else label.trim
end DiagnosticsFindingsText
