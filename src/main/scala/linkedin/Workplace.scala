package io.github.zrhmn.scout.linkedin

/** Represents the workplace type of a job. */
enum Workplace private (final val value: Int) {
    case OnSite extends Workplace(1)
    case Remote extends Workplace(2)
    case Hybrid extends Workplace(3)

    override def toString: String = this match {
        case OnSite => "On-Site"
        case Remote => "Remote"
        case Hybrid => "Hybrid"
    }
}

object Workplace {
    import cats.syntax.either.*

    /** Gets a workplace from its cardinal value.
      *
      * @param i
      *   the cardinal value or index of the workplace
      * @return
      *   Either the [[Workplace]] object or a [[FromIntError]]
      */
    def fromInt(i: Int) =
        Workplace.values.find(_.value == i)
            .toRight(FromIntError(i))

    /** Parses a workplace from a string into a [[Workplace]] object.
      *
      * @param s
      *   the string to parse
      * @return
      *   Either the parsed [[Workplace]] object or a [[FromStringError]]
      */
    def fromString(s: String) = {
        val onSite = """[Oo]n(?:[ -_]?[Ss]ite)?""".r
        val remote = """[Rr]emote""".r
        val hybrid = """[Hh]ybrid""".r

        s.trim match {
            case onSite() => OnSite.asRight
            case remote() => Remote.asRight
            case hybrid() => Hybrid.asRight
            case _        => FromStringError(s).asLeft
        }
    }

    /** An error occurred while getting a workplace from its cardinal value. */
    case class FromIntError(private val i: Int) extends Exception({
            lazy val allowed = s"[1..${Workplace.values.length}]"
            s"Invalid workplace index: $i not in $allowed"
        })

    /** An error occurred while parsing a workplace from a string. */
    case class FromStringError(private val s: String) extends Exception({
            lazy val allowed = values.map(_.toString).mkString("[", ", ", "]")
            s"Invalid workplace: '$s' not in $allowed"
        })
}
