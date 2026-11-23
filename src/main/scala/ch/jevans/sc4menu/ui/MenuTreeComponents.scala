package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.LocatedSubmenuButton

import java.awt.{Color, Component}
import javax.swing.{Icon, JLabel, JTree}
import javax.swing.tree.{DefaultMutableTreeNode, DefaultTreeCellRenderer}

enum TreeSearchMatch:
  case None
  case Direct
  case Descendant

enum MenuTreeButtonState:
  case DisplayEdited
  case ManagedPending
  case ManagedSaved
  case ManagedStaleOutput

final case class MenuTreePayload(
    label: String,
    parentId: Option[String],
    button: Option[LocatedSubmenuButton],
    searchMatch: TreeSearchMatch = TreeSearchMatch.None,
    buttonState: Option[MenuTreeButtonState] = None,
    expansionId: Option[String] = None
):
  override def toString: String = label

object MenuTreePayload:
  val OrphanedExpansionId = "synthetic:orphaned"

  def root: MenuTreePayload = MenuTreePayload(I18n.text("tree.root"), None, None)
  def group(
      label: String,
      searchMatch: TreeSearchMatch = TreeSearchMatch.None,
      expansionId: Option[String] = None
  ): MenuTreePayload =
    MenuTreePayload(label, None, None, searchMatch, expansionId = expansionId)
  def parent(label: String, id: String, searchMatch: TreeSearchMatch = TreeSearchMatch.None): MenuTreePayload =
    MenuTreePayload(label, Some(id), None, searchMatch)
  def button(
      label: String,
      button: LocatedSubmenuButton,
      searchMatch: TreeSearchMatch = TreeSearchMatch.None,
      buttonState: Option[MenuTreeButtonState] = None
  ): MenuTreePayload =
    MenuTreePayload(label, button.id, Some(button), searchMatch, buttonState)

final class MenuTreeRenderer(resolvePayloadIcon: MenuTreePayload => Option[Icon]) extends DefaultTreeCellRenderer:
  private val emptyIcon = EmptyIcon(24, 24)

  override def getTreeCellRendererComponent(
      tree: JTree,
      value: Any,
      selected: Boolean,
      expanded: Boolean,
      leaf: Boolean,
      row: Int,
      hasFocus: Boolean
  ): Component =
    val component =
      super.getTreeCellRendererComponent(tree, value, selected, expanded, leaf, row, hasFocus).asInstanceOf[JLabel]
    value match
      case node: DefaultMutableTreeNode =>
        node.getUserObject match
          case payload: MenuTreePayload =>
            val baseFont = Option(tree.getFont).getOrElse(component.getFont)
            component.setText(renderedLabel(payload))
            component.setIcon(resolvePayloadIcon(payload).getOrElse(emptyIcon))
            component.setFont(MenuTreeRowStyle.font(baseFont, payload.buttonState, payload.searchMatch))
            applyButtonStateColor(component, selected, payload.buttonState)
            applySearchColor(component, selected, payload.searchMatch)
          case other =>
            component.setText(String.valueOf(other))
            component.setIcon(emptyIcon)
      case other =>
        component.setText(String.valueOf(other))
        component.setIcon(emptyIcon)
    component.setIconTextGap(8)
    component

  private def applySearchColor(component: JLabel, selected: Boolean, searchMatch: TreeSearchMatch): Unit =
    if selected then return
    searchMatch match
      case TreeSearchMatch.Direct =>
        component.setForeground(Color(0xc69dff))
      case TreeSearchMatch.Descendant =>
        component.setForeground(Color(0x8f7ea8))
      case TreeSearchMatch.None =>
        ()

  private def applyButtonStateColor(component: JLabel, selected: Boolean, state: Option[MenuTreeButtonState]): Unit =
    if selected then return
    state match
      case Some(MenuTreeButtonState.DisplayEdited) if component.getForeground != Color(0xc69dff) =>
        component.setForeground(Color(0xb990f0))
      case Some(MenuTreeButtonState.ManagedPending) if component.getForeground != Color(0xc69dff) =>
        component.setForeground(Color(0xb990f0))
      case Some(MenuTreeButtonState.ManagedStaleOutput) =>
        component.setForeground(Color(0xffd166))
      case _ =>
        ()

  private def renderedLabel(payload: MenuTreePayload): String =
    MenuTreeButtonStateText.renderedLabel(payload)

object MenuTreeRenderer:
  def apply(resolvePayloadIcon: MenuTreePayload => Option[Icon]): MenuTreeRenderer =
    new MenuTreeRenderer(resolvePayloadIcon)

private[ui] object MenuTreeRowStyle:
  def font(baseFont: java.awt.Font, buttonState: Option[MenuTreeButtonState], searchMatch: TreeSearchMatch): java.awt.Font =
    val buttonFont =
      buttonState match
        case Some(MenuTreeButtonState.DisplayEdited | MenuTreeButtonState.ManagedPending | MenuTreeButtonState.ManagedStaleOutput) =>
          RowFontStyles.italic(baseFont)
        case _ =>
          baseFont
    searchMatch match
      case TreeSearchMatch.Direct     => RowFontStyles.bold(baseFont)
      case TreeSearchMatch.Descendant => RowFontStyles.italic(baseFont)
      case TreeSearchMatch.None       => buttonFont

private[ui] object MenuTreeButtonStateText:
  def renderedLabel(payload: MenuTreePayload): String =
    payload.buttonState match
      case Some(MenuTreeButtonState.DisplayEdited)       => s"${payload.label} (edited)"
      case Some(MenuTreeButtonState.ManagedPending)      => s"${payload.label} (pending)"
      case Some(MenuTreeButtonState.ManagedStaleOutput)  => s"${payload.label} (stale output)"
      case _                                             => payload.label
