package io.github.khanr1.tedscraper
package ted

import cats.effect.IO
import org.http4s.{HttpApp, MediaType, Response, Status}
import org.http4s.client.Client
import org.http4s.headers.{Accept, `Content-Type`}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import weaver.*

object TedApiClientSuite extends SimpleIOSuite:

  private given Logger[IO] = NoOpLogger[IO]

  private val xmlBody =
    """<?xml version="1.0" encoding="UTF-8"?><TED_EXPORT DOC_ID="565605-2026"/>"""

  /** Mimics the one behaviour of ted.europa.eu's per-notice XML route that this
    * suite is about: the resource is served as `application/xml`, and a request
    * whose Accept header doesn't allow that media type is refused with 406 Not
    * Acceptable — which is exactly what the status means.
    */
  private val tedLikeRoute: HttpApp[IO] = HttpApp[IO] { req =>
    val acceptsXml = req.headers
      .get[Accept]
      .forall(
        _.values.exists(_.mediaRange.satisfiedBy(MediaType.application.xml))
      )
    IO.pure {
      if acceptsXml then
        Response[IO](Status.Ok)
          .withEntity(xmlBody)
          .putHeaders(`Content-Type`(MediaType.application.xml))
      else Response[IO](Status.NotAcceptable)
    }
  }

  // Regression test. client.expect[A] derives Accept from EntityDecoder[F, A].consumes, and http4s'
  // default EntityDecoder[F, String] consumes `text/*` — so fetchXml used to advertise `Accept: text/*`
  // against a route serving application/xml and get 406 on every cold fetch. It looked intermittent
  // rather than total only because TED's edge cache serves an already-fetched notice without
  // re-negotiating, so notices someone had pulled before would succeed. Asserted through the real
  // fetchXml (not by inspecting headers directly) so it stays honest if the decoder is swapped again.
  test(
    "fetchXml advertises an Accept the origin will serve (regression: Accept: text/* got 406)"
  ) {
    TedApiClient[IO](Client.fromHttpApp(tedLikeRoute))
      .fetchXml("565605-2026")
      .map(xml => expect(xml == xmlBody))
  }
