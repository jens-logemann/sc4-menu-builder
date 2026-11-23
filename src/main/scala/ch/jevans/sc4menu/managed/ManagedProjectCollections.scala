package ch.jevans.sc4menu.managed

/** Every persisted collection item requires at least one distinct property. */
private[managed] object ManagedProjectCollections:
  def read[A](count: Int, propertyCount: Int, key: String)(readItem: Int => Either[String, A]): Either[String, Vector[A]] =
    if count < 0 then Left(s"$key must not be negative: $count")
    else if count > propertyCount then Left(s"$key exceeds the available serialized properties: $count > $propertyCount")
    else
      val result = Vector.newBuilder[A]
      var index = 0
      var error: Option[String] = None
      while index < count && error.isEmpty do
        readItem(index) match
          case Right(item) => result += item
          case Left(message) => error = Some(message)
        index += 1
      error match
        case Some(message) => Left(message)
        case None => Right(result.result())
