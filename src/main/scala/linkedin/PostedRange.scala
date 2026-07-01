package io.github.zrhmn.scout.linkedin

import java.time.Instant
import scala.concurrent.duration.*

/** Represents the range of time in the recent past a job was posted. */
case class PostedRange private (final val duration: FiniteDuration) {

    /** Returns the string representation of the [[scala.concurrent.duration.FiniteDuration]] that PostedRange wraps.
      */
    override def toString = duration.toString

    /** Returns the canonical string representation of the posted range. LinkedIn expects the "Time Posted Range"
      * parameters to be in the format "r${seconds}" where ${seconds} is the integer-value of the duration in seconds.
      */
    def toCanonicalString = s"r${duration.toSeconds}"

}

object PostedRange {
    import cats.syntax.either.*

    /** Creates a posted range from a [[scala.concurrent.duration.FiniteDuration]].
      *
      * @param duration
      *   the duration to create the posted range from
      * @return
      *   Either the created [[PostedRange]] object or a [[PostedRange.Error]]
      */
    def apply(duration: FiniteDuration) = duration.toSeconds.abs match {
        case secs if secs < 60 =>
            Error("duration too short, expect >= 1 minute").asLeft
        case secs if secs > 90.days.toSeconds =>
            Error("duration too long, expect <= 90 days").asLeft
        case _ => new PostedRange(duration).asRight
    }

    private def applyUnsafe(duration: FiniteDuration) =
        apply(duration).fold(throw _, identity)

    /** Parses a posted range from a [[scala.concurrent.duration.Duration]] string into a [[PostedRange]] object.
      *
      * @param s
      *   the string to parse
      * @return
      *   Either the parsed [[PostedRange]] object or a [[PostedRange.Error]]
      */
    def fromString(s: String) = Either.catchNonFatal(Duration(s)).flatMap {
        case finiteDuration: FiniteDuration =>
            apply(finiteDuration)
        case _ =>
            Error("invalid duration").asLeft
    }

    /** Parses a posted range from a canonical string into a [[PostedRange]] object. The canonical string representation
      * must be in the format "r${seconds}" where ${seconds} is the integer-value of the duration in seconds.
      *
      * @param s
      *   the canonical-representation string to parse
      * @return
      *   Either the parsed [[PostedRange]] object or a [[PostedRange.Error]]
      */
    def fromCanonicalString(s: String) = s.trim.toLowerCase match {
        case s if s.startsWith("r") =>
            s.drop(1)
                .toLongOption
                .toRight(Error("invalid duration"))
                .map(_.seconds)
                .flatMap(apply)
        case _ =>
            Error("bad canonical format, expected 'r<seconds>'").asLeft
    }

    /** Useful pre-defined posted ranges. */
    val Hour     = applyUnsafe(1.hour)
    val SixHours = applyUnsafe(6.hours)
    val HalfDay  = applyUnsafe(12.hours)
    val Day      = applyUnsafe(1.day)
    val Week     = applyUnsafe(7.days)
    val Month    = applyUnsafe(30.days)
    val Quarter  = applyUnsafe(90.days)

    /** Creates a posted range since a given [[java.time.Instant]]. */
    def since(time: Instant) = applyUnsafe({
        val javaDuration = java.time.Duration.between(time, Instant.now())
        javaDuration.toSeconds.seconds
    })

    /** An error occurred while creating or parsing a [[PostedRange]]. */
    case class Error(private val reason: String) extends Exception(s"Invalid posted range: '$reason'")
}
