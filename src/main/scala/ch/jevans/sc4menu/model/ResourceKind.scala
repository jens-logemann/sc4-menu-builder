package ch.jevans.sc4menu.model

enum ResourceKind:
  case Exemplar
  case Cohort
  case LText
  case PngImage
  case FshImage
  case DbdfDirectory
  case Unknown

object ResourceKind:
  def fromTgi(tgi: TgiKey): ResourceKind =
    if tgi == TgiKey.DbdfDirectory then ResourceKind.DbdfDirectory
    else
      tgi.tid match
        case TgiKey.ExemplarType => ResourceKind.Exemplar
        case TgiKey.CohortType   => ResourceKind.Cohort
        case TgiKey.LTextType    => ResourceKind.LText
        case TgiKey.PngType      => ResourceKind.PngImage
        case TgiKey.FshType      => ResourceKind.FshImage
        case _                   => ResourceKind.Unknown
