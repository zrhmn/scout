package io.github.zrhmn.scout.linkedin

/** Posted experience level of a job. */
enum Experience private (final val value: Int) {
    case Internship     extends Experience(1)
    case EntryLevel     extends Experience(2)
    case Associate      extends Experience(3)
    case MidSeniorLevel extends Experience(4)
    case Director       extends Experience(5)
    case Executive      extends Experience(6)

    override def toString: String = this match {
        case Internship     => "Internship"
        case EntryLevel     => "Entry Level"
        case Associate      => "Associate"
        case MidSeniorLevel => "Mid-Senior Level"
        case Director       => "Director"
        case Executive      => "Executive"
    }
}

object Experience {
    import cats.syntax.either.*

    /** Gets an experience level from its cardinal value.
      *
      * @param i
      *   the cardinal value or index of the experience level
      * @return
      *   Either the [[Experience]] object or a [[FromIntError]]
      */
    def fromInt(i: Int) =
        Experience.values.find(_.value == i)
            .toRight(FromIntError(i))

    /** Parses an experience level from a string into a [[Experience]] object.
      *
      * @param s
      *   the string to parse
      * @return
      *   Either the parsed [[Experience]] object or a [[FromStringError]]
      */
    def fromString(s: String) = {
        val internship     = """[Ii]ntern(?:ship)?""".r
        val entryLevel     = """[Ee]ntry(?:[ -_]?[Ll]evel)""".r
        val associate      = """[Aa]ssociate""".r
        val midSeniorLevel = """(?:(?:[Mm]id(?:[ -_]?[Ss]enior)?)|(?:[ -_]?[Ss]enior))(?:[ -_]?[Ll]evel)?""".r
        val director       = """[Dd]ir(?:ector)?""".r
        val executive      = """[Ee]xec(?:utive)?""".r

        s.trim match {
            case internship()     => Internship.asRight
            case entryLevel()     => EntryLevel.asRight
            case associate()      => Associate.asRight
            case midSeniorLevel() => MidSeniorLevel.asRight
            case director()       => Director.asRight
            case executive()      => Executive.asRight

            case _ => FromStringError(s).asLeft
        }
    }

    /** An error occurred while getting an experience level from its cardinal value. */
    case class FromIntError(private val i: Int)
        extends Exception({
            lazy val allowed = s"[1..${Experience.values.length}]"
            s"Invalid experience level index: $i not in $allowed"
        })

    /** An error occurred while parsing an experience level from a string. */
    case class FromStringError(private val s: String)
        extends Exception({
            lazy val allowed = values.map(_.toString).mkString("[", ", ", "]")
            s"Invalid experience level: '$s' not in $allowed"
        })
}
