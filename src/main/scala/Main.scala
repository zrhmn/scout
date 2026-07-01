package io.github.zrhmn.scout

import cats.effect.{IO, ExitCode}
import cats.syntax.all.*
import com.monovore.decline.effect.CommandIOApp
import io.github.zrhmn.scout.linkedin.Query
import com.monovore.decline.Opts
import org.typelevel.log4cats.extras.LogLevel
import com.monovore.decline.Argument

object Main extends CommandIOApp(
      name = "scout",
      header = "Scout jobs for Zia",
      version = BuildInfo.version,
      helpFlag = true,
    ) {
    override def main = (
      Opts.option[LogLevel]("log-level", "HTTP client log level").orNone,
      Query.opts,
    ).mapN { (logLevel, query) =>
        Client[IO](logLevel).use { client =>
            query.run[IO](client)
                .evalMap { posting =>
                    IO.println(
                      s"${posting.id}: ${posting.title} at ${posting.company} in ${posting.location} posted ${posting.postedAt}",
                    )
                }
                .compile.drain.as(ExitCode.Success)
        }
    }

    given Argument[LogLevel] = Argument.from("level") { s =>
        LogLevel.fromString(s).toRight(s"Invalid log-level: $s").toValidatedNel
    }
}
