package ch.jevans.sc4menu.managed

/** Physical persistence and session publication are separate outcomes. */
enum ManagedProjectSaveOutcome:
  case Published(load: ManagedProjectLoad)
  case Unpublished(load: ManagedProjectLoad)
  case PublicationFailed(load: ManagedProjectLoad, error: Throwable)
  case Failed(message: String)
  case Rejected(message: String)

  def physicallySaved: Boolean = this match
    case Published(_) | Unpublished(_) | PublicationFailed(_, _) => true
    case _ => false

  def retryable: Boolean = this match
    case Failed(_) => true
    case _ => false

  def toEither: Either[String, ManagedProjectLoad] = this match
    case Published(load) => Right(load)
    case Unpublished(load) =>
      Left(s"Managed project file ${load.path} was saved, but the session or save intent changed before publication; current session state was preserved.")
    case PublicationFailed(load, error) =>
      Left(s"Managed project file ${load.path} was saved, but publication failed: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")
    case Failed(message) => Left(message)
    case Rejected(message) => Left(message)

object ManagedProjectSaveOutcome:
  def fromEither(result: Either[String, ManagedProjectLoad]): ManagedProjectSaveOutcome = result match
    case Right(load) => ManagedProjectSaveOutcome.Published(load)
    case Left(message) => ManagedProjectSaveOutcome.Failed(message)
