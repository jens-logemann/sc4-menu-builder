package ch.jevans.sc4menu.scan

import java.nio.file.Path
import java.util.Locale

object PluginLoadOrder:
  // Empirical SC4/Windows-like collation for plugin source precedence.
  // Observed source precedence puts punctuation after letters/digits, unlike raw Unicode.
  // For example, zz_sc4-menu-builder sorts before z_Synthetic Submenus.
  def sortKey(path: Path): String =
    normalized(path).flatMap(weightedCharacter)

  def identityKey(path: Path): String =
    normalized(path)

  def samePath(left: Path, right: Path): Boolean =
    identityKey(left) == identityKey(right)

  def sortByPath[A](values: Vector[A])(path: A => Path): Vector[A] =
    values.sortBy(value => sortKey(path(value)))

  private def normalized(path: Path): String =
    path.normalize().toString.replace('\\', '/').toLowerCase(Locale.ROOT)

  private def weightedCharacter(character: Char): String =
    if character == '/' then "\u0000"
    else if Character.isLetterOrDigit(character) then s"\u0001$character"
    else if Character.isWhitespace(character) then s"\u0002$character"
    else s"\u0003$character"
