package ch.jevans.sc4menu.search

import java.util.Locale

final case class SearchTextQuery private (tokens: Vector[String]):
  def isEmpty: Boolean =
    tokens.isEmpty

  def nonEmpty: Boolean =
    tokens.nonEmpty

  def matchesNormalized(searchText: String): Boolean =
    tokens.isEmpty || tokens.forall(searchText.contains)

  def matchesText(values: Iterable[String]): Boolean =
    matchesNormalized(SearchTextQuery.normalize(values))

object SearchTextQuery:
  val Empty: SearchTextQuery =
    SearchTextQuery(Vector.empty)

  def fromUserInput(input: String): SearchTextQuery =
    fromNormalized(input.toLowerCase(Locale.ROOT))

  def fromNormalized(input: String): SearchTextQuery =
    val tokens = input.trim.split("\\s+").toVector.filter(_.nonEmpty)
    if tokens.isEmpty then Empty else SearchTextQuery(tokens)

  def normalize(values: Iterable[String]): String =
    values.mkString(" ").toLowerCase(Locale.ROOT)
