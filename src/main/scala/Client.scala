package io.github.zrhmn.scout

import scala.concurrent.duration.*

import cats.effect.{Async, Temporal}

import fs2.io.net.Network
import org.http4s.client.Client as Http4sClient
import org.http4s.client.middleware.{Logger, Retry, RetryPolicy}
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.{Request, Response, Status}
import org.typelevel.log4cats.LoggerName
import org.typelevel.log4cats.extras.LogLevel
import org.typelevel.log4cats.slf4j.Slf4jLogger

private object Client {
    def apply[F[_]: Async: Network](logLevel: Option[LogLevel]) =
        EmberClientBuilder.default
            .withHttp2
            .withMaxResponseHeaderSize(1024 * 1024)
            .build
            .map { c => retry(c) }
            .map { c => logLevel.fold(c)(log(c, _)) }

    private def retry[F[_]: Temporal](client: Http4sClient[F]) = {
        def retriable(request: Request[F], result: Either[Throwable, Response[F]]) = {
            val retriableStatuses = RetryPolicy.RetriableStatuses + Status.TooManyRequests
            request.method.isIdempotent && RetryPolicy.isErrorOrStatus(result, retriableStatuses)
        }

        def policy = RetryPolicy(
          backoff = RetryPolicy.exponentialBackoff(maxWait = 30.seconds, maxRetry = 5),
          retriable = retriable,
        )

        Retry(policy)(client)
    }

    private def log[F[_]: Async](client: Http4sClient[F], logLevel: LogLevel) = {
        val log = Slf4jLogger.getLogger(name = LoggerName("io.github.zrhmn.scout.Client"))

        val logAction = logLevel match {
            case LogLevel.Error => log.error(_: String)
            case LogLevel.Warn  => log.warn(_: String)
            case LogLevel.Info  => log.info(_: String)
            case LogLevel.Debug => log.debug(_: String)
            case LogLevel.Trace => log.trace(_: String)
        }

        Logger(
          logHeaders = true,
          logBody = false,
          logAction = Some(logAction),
        )(client)
    }
}
