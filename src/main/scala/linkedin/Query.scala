package io.github.zrhmn.scout.linkedin

import scala.jdk.CollectionConverters.*

import cats.effect.Async
import cats.syntax.all.*

import fs2.Stream
import org.http4s.client.Client
import org.http4s.syntax.all.*
import org.http4s.{DecodeResult, EntityDecoder, Uri}
import org.jsoup.Jsoup

/** Query parameters for a LinkedIn jobs search. */
case class Query(
    keywords: Option[Keywords] = None,
    location: Option[String] = None,
    distance: Option[Int] = None,

    // Advanced filters
    postedRange: Option[PostedRange] = None,
    workplaceTypes: Set[Workplace] = Set.empty,
    employmentTypes: Set[Employment] = Set.empty,
    experienceLevels: Set[Experience] = Set.empty,
    companyIds: Set[String] = Set.empty,
    cityIds: Set[String] = Set.empty,
    lowVolume: Boolean = false,
    easyApply: Boolean = false,
) {
    private def toMap: Map[String, String] = Map.empty[String, String]
        ++ keywords.map(k => "keywords" -> k.toString)
        ++ location.map(l => "location" -> l)
        ++ distance.map(d => "distance" -> d.toString)
        ++ postedRange.map(pr => "f_TPR" -> pr.toCanonicalString)
        ++ workplaceTypes.map(_.value.toString).mkString(",").some.filter(_.nonEmpty).map("f_WT" -> _)
        ++ employmentTypes.map(_.value.toString).mkString(",").some.filter(_.nonEmpty).map("f_JT" -> _)
        ++ experienceLevels.map(_.value.toString).mkString(",").some.filter(_.nonEmpty).map("f_E" -> _)
        ++ companyIds.mkString(",").some.filter(_.nonEmpty).map("f_C" -> _)
        ++ cityIds.mkString(",").some.filter(_.nonEmpty).map("f_PP" -> _)
        ++ (if lowVolume then ("f_JIYN" -> "1").some else none)
        ++ (if easyApply then ("f_AL" -> "1").some else none)

    private def page[F[_]: Async](client: Client[F])(offset: Int) = {
        val query = toMap ++ offset.some.filter(_ > 0).map("start" -> _.toString)
        val uri   = Query.url.withQueryParams(query)

        client.expect(uri)(jsoupEntityDecoder(uri.some))
            .map(_.select("li > div.base-card").asScala.toVector)
            .flatMap(_.traverse(Posting.fromElement).liftTo)
            .map { postings =>
                val nextOffset = (offset + postings.size).some.filter(_ <= 999 && postings.nonEmpty)
                (postings, nextOffset)
            }
    }

    def run[F[_]: Async](client: Client[F]) = {
        Stream.unfoldLoopEval(0)(page(client)).flatMap(Stream.emits)
    }
}

object Query {
    val url = uri"https://www.linkedin.com/jobs-guest/jobs/api/seeMoreJobPostings/search"

    def opts = QueryOpts.apply
}

private def jsoupEntityDecoder[F[_]: Async](baseUri: Option[Uri] = None) =
    EntityDecoder.text.flatMapR { html =>
        DecodeResult.success(Async[F].delay {
            Jsoup.parse(html, baseUri.fold(null: String)(_.renderString))
        })
    }
