package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit

import java.awt.{BorderLayout, Dimension}
import java.nio.file.Path
import javax.swing.*

final class EntryDetailsPanel(
    openFileReference: Path => Unit = _ => (),
    resolveFileTarget: String => Option[Path] = _ => None
) extends JPanel(BorderLayout()):
  private val technicalDetails = RichDetailsPane(openFileReference, resolveFileTarget)
  private var plainText = ""

  setBackground(UIManager.getColor("TextArea.background"))
  setMinimumSize(Dimension(0, 0))
  add(content(), BorderLayout.CENTER)
  showEmpty()

  def showEmpty(): Unit =
    setDetailsText(noEntrySelectedText)

  def showMultiple(summary: String): Unit =
    setDetailsText(
      (Vector(
        I18n.text("entries.details.multiple.title"),
        I18n.text("entries.details.multiple.guidance"),
        ""
      ) ++ summaryLines(summary)).mkString(System.lineSeparator())
    )

  def showEntry(entryRow: EntryTableRow, managedEdit: Option[ManagedDisplayResourceEdit], details: String): Unit =
    val guidance =
      if managedEdit.nonEmpty || EntryResourceEditSupport.canEdit(entryRow) then DetailTextGuidance.EditAndMoveHint
      else EntryResourceEditSupport.editBlockReason(entryRow).getOrElse(I18n.text("entries.details.readOnly"))
    setDetailsText(DetailTextGuidance.insertAfterTitle(details, entryRow.displayLabel, guidance))

  private def content(): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBackground(UIManager.getColor("TextArea.background"))
    panel.add(detailsPane(), BorderLayout.CENTER)
    panel

  private def detailsPane(): JComponent =
    technicalDetails.setBackground(UIManager.getColor("TextArea.background"))
    technicalDetails.setForeground(UIManager.getColor("TextArea.foreground"))
    val pane = AutoHideScrollPane(technicalDetails)
    pane.setPreferredSize(Dimension(160, 120))
    pane

  private def setDetailsText(text: String): Unit =
    plainText = text
    technicalDetails.setPlainText(text)

  private def summaryLines(text: String): Vector[String] =
    text.replace("\r\n", "\n").replace('\r', '\n').split("\n", -1).toVector

  private[sc4menu] def detailsTextForTest: String =
    plainText

  private def noEntrySelectedText: String =
    (Vector(
      I18n.text("entries.details.empty.title"),
      I18n.text("entries.details.empty.description"),
    ) ++ DetailTextGuidance.usefulActions(
      DetailTextGuidance.EditAndMoveHint,
      I18n.text("entries.details.empty.contextMenuAction"),
      I18n.text("entries.details.empty.searchAction")
    )).mkString(System.lineSeparator())
