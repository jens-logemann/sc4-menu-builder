package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.AppInfo

import com.formdev.flatlaf.FlatDarkLaf

import java.awt.{Color, Font}
import javax.swing.{BorderFactory, ToolTipManager, UIManager}

object Sc4pacLookAndFeel:
  val AppName = AppInfo.name
  private val TooltipDismissDelayMs = 120000
  private val TooltipInitialDelayMs = 500
  private val TooltipReshowDelayMs = 80

  def configurePlatformProperties(): Unit =
    System.setProperty("apple.awt.application.name", AppName)
    System.setProperty("com.apple.mrj.application.apple.menu.about.name", AppName)
    System.setProperty("apple.awt.application.appearance", "system")
    System.setProperty("apple.laf.useScreenMenuBar", "true")

  def setup(): Unit =
    configurePlatformProperties()

    FlatDarkLaf.setup()

    UIManager.put("Component.arc", Int.box(12))
    UIManager.put("Button.arc", Int.box(22))
    UIManager.put("TextComponent.arc", Int.box(12))
    UIManager.put("TabbedPane.tabType", "card")
    UIManager.put("TabbedPane.showTabSeparators", false)
    UIManager.put("TabbedPane.tabHeight", Int.box(36))
    UIManager.put("Table.rowHeight", Int.box(28))
    UIManager.put("Tree.rowHeight", Int.box(28))
    UIManager.put("SplitPane.dividerSize", Int.box(1))
    UIManager.put("SplitPaneDivider.border", BorderFactory.createEmptyBorder())
    UIManager.put("ScrollPane.border", BorderFactory.createEmptyBorder())
    UIManager.put("ScrollBar.showButtons", false)
    UIManager.put("ScrollBar.width", Int.box(8))
    UIManager.put("ScrollBar.thumbArc", Int.box(999))
    UIManager.put("ScrollBar.trackArc", Int.box(999))

    val black = Color.BLACK
    val surface = Color(0x111015)
    val panel = Color(0x17151d)
    val panelRaised = Color(0x211d2b)
    val accent = Color(0xae7cf4)
    val accentDim = Color(0x3f344e)
    val text = Color(0xe6e1ea)
    val muted = Color(0xa7a0ad)

    UIManager.put("Panel.background", surface)
    UIManager.put("Table.background", black)
    UIManager.put("TableHeader.background", black)
    UIManager.put("TableHeader.foreground", text)
    UIManager.put("TableHeader.separatorColor", Color(0x3c3744))
    UIManager.put("Tree.background", panel)
    UIManager.put("TextArea.background", panel)
    UIManager.put("TextField.background", panelRaised)
    UIManager.put("TextField.foreground", text)
    UIManager.put("TextField.caretForeground", text)
    UIManager.put("Label.foreground", text)
    UIManager.put("Button.foreground", text)
    UIManager.put("Button.background", panelRaised)
    UIManager.put("Button.default.background", accent)
    UIManager.put("Button.default.foreground", Color(0x18131f))
    UIManager.put("TabbedPane.selectedBackground", panelRaised)
    UIManager.put("TabbedPane.background", black)
    UIManager.put("TabbedPane.tabAreaBackground", black)
    UIManager.put("TabbedPane.contentAreaColor", black)
    UIManager.put("TabbedPane.foreground", muted)
    UIManager.put("TabbedPane.selectedForeground", accent)
    UIManager.put("Component.focusColor", accent)
    UIManager.put("Table.selectionBackground", accentDim)
    UIManager.put("Table.selectionForeground", text)
    UIManager.put("Tree.selectionBackground", accentDim)
    UIManager.put("Tree.selectionForeground", text)
    UIManager.put("TextField.placeholderForeground", muted)
    UIManager.put("ScrollBar.track", surface)
    UIManager.put("ScrollBar.thumb", Color(0x51465f))
    UIManager.put("ScrollBar.hoverThumbColor", accentDim)
    configureTooltips()

    Option(UIManager.getFont("defaultFont")).foreach { base =>
      val font = Font(base.getName, Font.PLAIN, 13)
      UIManager.put("defaultFont", font)
      UIManager.put("Table.font", font)
      UIManager.put("Tree.font", font)
      UIManager.put("TextArea.font", Font(Font.MONOSPACED, Font.PLAIN, 12))
    }

  private def configureTooltips(): Unit =
    val manager = ToolTipManager.sharedInstance()
    manager.setInitialDelay(TooltipInitialDelayMs)
    manager.setReshowDelay(TooltipReshowDelayMs)
    manager.setDismissDelay(TooltipDismissDelayMs)
    TooltipDismissalOnMove.install()
