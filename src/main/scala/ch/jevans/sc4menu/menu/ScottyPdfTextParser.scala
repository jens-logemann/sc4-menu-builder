package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.Hex

final case class ScottyPdfNode(label: String, id: String)

final case class ScottyPdfTextParseResult(
    nodes: Vector[ScottyPdfNode],
    incompleteLabels: Vector[String],
    footerLines: Vector[String]
):
  def nodeCount: Int = nodes.size

object ScottyPdfTextParser:
  private val HexLine = "(?i)^0x[0-9a-f]{1,8}$".r
  private val FooterPrefixes =
    Vector(
      "Scoty SUBMENU TREE",
      "Memo DLL Submenus base",
      "SC4E Airport submenus",
      "CAM AMPS submenus",
      "RSC204 submenus proposal",
      "Scoty submenus proposal"
    )

  def parse(text: String): ScottyPdfTextParseResult =
    val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
    val nodes = Vector.newBuilder[ScottyPdfNode]
    val incomplete = Vector.newBuilder[String]
    val footer = Vector.newBuilder[String]

    var pendingLabel: Option[String] = None

    lines.foreach { line =>
      if isFooter(line) then footer += line
      else
        line match
          case HexLine() =>
            pendingLabel match
              case Some(label) =>
                Hex.parseU32(line) match
                  case Right(id) => nodes += ScottyPdfNode(label, Hex.u32(id))
                  case Left(_)   => incomplete += label
                pendingLabel = None
              case None =>
                incomplete += line
          case "0x" =>
            pendingLabel.foreach(incomplete += _)
            pendingLabel = None
          case _ =>
            pendingLabel.foreach(incomplete += _)
            pendingLabel = Some(line)
    }

    pendingLabel.foreach(incomplete += _)

    ScottyPdfTextParseResult(nodes.result(), incomplete.result(), footer.result())

  private def isFooter(line: String): Boolean =
    FooterPrefixes.exists(prefix => line.startsWith(prefix)) || line.matches("\\d{2}/\\d{2}/\\d{4}")
