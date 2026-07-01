package io.github.zrhmn.scout.linkedin

import com.monovore.decline.Opts
import com.monovore.decline.Argument
import cats.syntax.all.*

private object QueryOpts {
    given Argument[Keywords] = Argument.from("keywords-expr") {
        Keywords.fromString(_).leftMap(_.toString).toValidatedNel
    }

    given Argument[PostedRange] = Argument.from("duration") {
        PostedRange.fromString(_).leftMap(_.toString).toValidatedNel
    }

    given Argument[Workplace] = Argument.from("workplace-type") {
        Workplace.fromString(_).leftMap(_.toString).toValidatedNel
    }

    given Argument[Employment] = Argument.from("employment-type") {
        Employment.fromString(_).leftMap(_.toString).toValidatedNel
    }

    given Argument[Experience] = Argument.from("experience-level") {
        Experience.fromString(_).leftMap(_.toString).toValidatedNel
    }

    def apply = (
      Opts.option[Keywords](
        "keywords",
        "Search keywords expression (e.g. \"scala\" or \"scala AND java OR python\" etc.)",
      ).orNone,
      Opts.option[String](
        "location",
        "Search location (e.g. \"San Francisco, CA\" or \"London, UK\" etc.)",
      ).orNone,
      Opts.option[Int](
        "distance",
        "Search distance from location in miles (e.g. 10, 20, 30, etc.)",
      ).orNone,
      Opts.option[PostedRange](
        "posted-range",
        "Time range for jobs posted (e.g. \"1 hour\" or \"7 days\" etc.",
      ).orNone,
      Opts.options[Workplace](
        "workplace-type",
        s"Workplace type ${Workplace.values.map(_.toString).mkString("(", "|", ")")}",
      ).orEmpty.map(_.toSet),
      Opts.options[Employment](
        "employment-type",
        s"Employment category ${Employment.values.map(_.toString).mkString("(", "|", ")")}",
      ).orEmpty.map(_.toSet),
      Opts.options[Experience](
        "experience-level",
        s"Job experience level ${Experience.values.map(_.toString).mkString("(", "|", ")")}",
      ).orEmpty.map(_.toSet),
      Opts.options[String](
        "company-id",
        "LinkedIn-specific company ID",
      ).orEmpty.map(_.toSet),
      Opts.options[String](
        "city-id",
        "LinkedIn-specific city ID",
      ).orEmpty.map(_.toSet),
      Opts.flag("low-volume", "Search low volume jobs").orFalse,
      Opts.flag("easy-apply", "Search easy apply jobs").orFalse,
    )
        .mapN(Query.apply)
}
