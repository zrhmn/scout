package io.github.zrhmn.scout.linkedin

enum Employment private (final val value: Char) {
    case FullTime   extends Employment('F')
    case PartTime   extends Employment('P')
    case Contract   extends Employment('C')
    case Internship extends Employment('I')
    case Temporary  extends Employment('T')
    case Volunteer  extends Employment('V')

    /** Returns the string representation of the [[Employment]] object. */
    override def toString: String = this match {
        case FullTime   => "Full-Time"
        case PartTime   => "Part-Time"
        case Contract   => "Contract"
        case Internship => "Internship"
        case Temporary  => "Temporary"
        case Volunteer  => "Volunteer"
    }
}

object Employment {
    import cats.syntax.either.*

    /** Gets an employment type from its character value.
      *
      * @param c
      *   the character value to get the employment type from
      * @return
      *   Either the [[Employment]] object or a [[FromCharError]]
      */
    def fromChar(c: Char) =
        Employment.values.find(_.value == c)
            .toRight(FromCharError(c))

    /** Parses an employment type from a string into a [[Employment]] object.
      *
      * @param s
      *   the string to parse
      * @return
      *   Either the parsed [[Employment]] object or a [[FromStringError]]
      */
    def fromString(s: String) = {
        val fullTime   = """[Ff]ull(?:[ -_]?[Tt]ime)?""".r
        val partTime   = """[Pp]art(?:[ -_]?[Tt]ime)?""".r
        val contract   = """[Cc]ontract""".r
        val internship = """[Ii]ntern(?:ship)?""".r
        val temporary  = """[Tt]emp(?:orary)""".r
        val volunteer  = """[Vv]olunteer""".r

        s.trim match {
            case fullTime()   => FullTime.asRight
            case partTime()   => PartTime.asRight
            case contract()   => Contract.asRight
            case internship() => Internship.asRight
            case temporary()  => Temporary.asRight
            case volunteer()  => Volunteer.asRight

            case _ => FromStringError(s).asLeft
        }
    }

    /** An error occurred while getting an employment type from its character value. */
    case class FromCharError(private val c: Char) extends Exception({
            lazy val allowed = s"[${Employment.values.map(_.value).mkString("[", ", ", "]")}]"
            s"Invalid employment type: '$c' not in $allowed"
        })

    /** An error occurred while parsing an employment type from a string. */
    case class FromStringError(private val s: String) extends Exception({
            lazy val allowed = values.map(_.toString).mkString("[", ", ", "]")
            s"Invalid employment type: '$s' not in $allowed"
        })
}
