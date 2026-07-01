package io.github.zrhmn.scout.linkedin

import scala.jdk.CollectionConverters.*

import cats.syntax.all.*

import org.http4s.Uri
import org.jsoup.nodes.Element

case class Posting(
    id: String,
    title: String,
    company: String,
    location: String,
    postedAt: String,
)

object Posting {
    def fromElement(element: Element) = {
        def extractId(element: Element) = for {
            anchor <- element.select("[class*=_full-link]").asScala
                .headOption
                .toRight(ExtractionError(s"Missing full-link anchor from base card element", element.some))
            href <- anchor.attr("href").some.filter(_.nonEmpty)
                .toRight(ExtractionError(s"Missing href from full-link anchor in base card element", element.some))
            uri <- Uri.fromString(href)
                .leftMap { err =>
                    ExtractionError(s"Bad href in full-link anchor of base card element", element.some, err.some)
                }
            id <- uri.path.segments.lastOption.flatMap(_.decoded().split('-').lastOption)
                .toRight(ExtractionError(s"Missing job ID from href in base card element", element.some))
        } yield id

        def extractTitle(element: Element) =
            element.select("[class*=_title]").asScala
                .headOption.map(_.text).filter(_.nonEmpty)
                .toRight(ExtractionError(s"Missing title from base card element", element.some))

        def extractCompany(element: Element) =
            element.select("[class*=_subtitle]").asScala
                .headOption.map(_.text).filter(_.nonEmpty)
                .toRight(ExtractionError(s"Missing company name (subtitle) from base card element", element.some))

        def extractLocation(element: Element) =
            element.select("[class*=_location]").asScala
                .headOption.map(_.text).filter(_.nonEmpty)
                .toRight(ExtractionError(s"Missing location from base card element", element.some))

        def extractPostDate(element: Element) =
            element.select("[class*=listdate]").asScala
                .headOption.map(_.text).filter(_.nonEmpty)
                .toRight(ExtractionError(s"Missing post date from base card element", element.some))

        for {
            id       <- extractId(element)
            title    <- extractTitle(element)
            company  <- extractCompany(element)
            location <- extractLocation(element)
            postedAt <- extractPostDate(element)
        } yield Posting(id, title, company, location, postedAt)
    }

    case class ExtractionError(message: String, element: Option[Element] = None, error: Option[Throwable] = None)
        extends RuntimeException(message, error.orNull)
}
