package io.github.khanr1.tedscraper

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.syntax.all.*
import fs2.Stream
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import weaver.*

import scala.concurrent.duration.Duration

import io.github.khanr1.tedscraper.eforms.{
  Notice,
  NoticeId,
  NoticeMetadata,
  NoticeSubtypeCode,
  PinNotice,
  SdkVersion
}
import io.github.khanr1.tedscraper.repositories.{NoticeArchive, TedClient}
import io.github.khanr1.tedscraper.services.TedSyncService

// Exercises TedSyncService purely against TedClient/NoticeArchive fakes (no TedApiClient / no
// FileNoticeArchive, no network, no filesystem) — that's the whole point of the interfaces living
// in 02-core: the sync logic (archive-first, fetch-on-miss, drop-on-failure) is testable in
// isolation from anything HTTP- or disk-backed.
object TedSyncServiceSuite extends SimpleIOSuite:

  private given Logger[IO] = NoOpLogger[IO]

  // Real runs throttle between fetches (see TedSyncService.defaultFetchDelay) to avoid TED's rate
  // limiting; these stubs never touch the network, so tests skip that delay to stay fast. Circuit-
  // breaker tests override maxConsecutiveFailures explicitly rather than relying on this default, so
  // they stay correct regardless of how the production threshold is tuned later.
  private def makeSvc(
      client: TedClient[IO],
      archive: NoticeArchive[IO],
      maxConsecutiveFailures: Int = 20
  ): TedSyncService[IO] =
    TedSyncService.make[IO](
      client,
      archive,
      fetchDelay = Duration.Zero,
      maxConsecutiveFailures = maxConsecutiveFailures
    )

  // ── Minimal eForms fixture builder ──────────────────────────────────────────
  // Mirrors the `meta`/`notice` helpers in EFormsNoticeServiceSuite: the cheapest possible
  // Notice/NoticeForm that TedNotice.EForms can wrap. Deterministic per id, so two calls with the
  // same id produce case-class-equal TedNotice values.

  private val subtype = NoticeSubtypeCode.unsafe("pin-buyer")

  private def minimalNotice(id: String): TedNotice =
    val meta = NoticeMetadata(
      noticeId = NoticeId.unsafe(id),
      sdkVersion = SdkVersion.unsafe("eforms-sdk-1.10"),
      contractFolderId = None,
      issueDate = None,
      issueTime = None,
      noticeTypeCode = subtype,
      language = None,
      regulatoryDomain = None,
      versionId = None,
      noticePublicationId = None,
      gazetteId = None,
      publicationDate = None
    )
    val notice = Notice(
      metadata = meta,
      buyers = Nil,
      organizations = Nil,
      lots = Nil,
      lotsGroups = Nil,
      parts = Nil,
      noticeResult = None,
      procedureScope = None,
      procedureCode = None,
      procedureJustification = None
    )
    TedNotice.EForms(PinNotice(subtype, notice))

  // ── Stub TedClient / NoticeArchive ───────────────────────────────────────────

  /** A stub TedClient whose `search` yields a fixed id list, and whose
    * `fetchXml` records every id it's called with (so tests can assert the
    * network path was — or wasn't — hit) and fails for any id in `failingIds`.
    */
  private final case class ClientFixture(
      client: TedClient[IO],
      fetchCalls: IO[List[String]]
  )

  private def stubClient(
      ids: List[String],
      failingIds: Set[String] = Set.empty
  ): IO[ClientFixture] =
    Ref.of[IO, List[String]](Nil).map { log =>
      val client = new TedClient[IO]:
        def search(query: String): Stream[IO, String] = Stream.emits(ids)
        def fetchXml(publicationNumber: String): IO[String] =
          log.update(_ :+ publicationNumber) *> {
            if failingIds(publicationNumber)
            then
              IO.raiseError(
                new RuntimeException(s"fetch failed: $publicationNumber")
              )
            else IO.pure(s"""<raw-xml id="$publicationNumber"/>""")
          }
      ClientFixture(client, log.get)
    }

  /** A stub NoticeArchive backed by an in-memory map, seeded with `initial`
    * entries (archive hits). `save` fails for any id in `saveFailingIds`;
    * otherwise it stores and returns a fresh `minimalNotice` for that id,
    * exactly as a real archive would persist-then-return.
    */
  private def stubArchive(
      initial: Map[String, TedNotice] = Map.empty,
      saveFailingIds: Set[String] = Set.empty
  ): IO[NoticeArchive[IO]] =
    Ref.of[IO, Map[String, TedNotice]](initial).map { store =>
      new NoticeArchive[IO]:
        def get(publicationNumber: String): IO[Option[TedNotice]] =
          store.get.map(_.get(publicationNumber))
        def save(publicationNumber: String, rawXml: String): IO[TedNotice] =
          if saveFailingIds(publicationNumber)
          then
            IO.raiseError(
              new RuntimeException(s"save failed: $publicationNumber")
            )
          else
            val notice = minimalNotice(publicationNumber)
            store.update(_ + (publicationNumber -> notice)).as(notice)
    }

  // ── Archive hit ───────────────────────────────────────────────────────────

  test(
    "archive hit: an already-archived id is emitted without calling fetchXml"
  ) {
    val id = "archived-1"
    val archivedNotice = minimalNotice(id)
    for
      clientFixture <- stubClient(List(id))
      archive <- stubArchive(initial = Map(id -> archivedNotice))
      svc = makeSvc(clientFixture.client, archive)
      results <- svc.notices("query").compile.toList
      fetchCalls <- clientFixture.fetchCalls
    yield expect(results == List(archivedNotice)) and
      expect(fetchCalls.isEmpty)
  }

  // ── Archive miss ──────────────────────────────────────────────────────────

  test("archive miss: fetches xml, saves it, and emits the resulting notice") {
    val id = "missing-1"
    for
      clientFixture <- stubClient(List(id))
      archive <- stubArchive()
      svc = makeSvc(clientFixture.client, archive)
      results <- svc.notices("query").compile.toList
      fetchCalls <- clientFixture.fetchCalls
      stored <- archive.get(id)
    yield expect(fetchCalls == List(id)) and
      expect(results == List(minimalNotice(id))) and
      expect(stored.contains(minimalNotice(id)))
  }

  // ── Resilience ────────────────────────────────────────────────────────────

  test(
    "resilience: a failing fetchXml drops only that id, others still succeed"
  ) {
    val ids = List("ok-1", "boom", "ok-2")
    for
      clientFixture <- stubClient(ids, failingIds = Set("boom"))
      archive <- stubArchive()
      svc = makeSvc(clientFixture.client, archive)
      results <- svc.notices("query").compile.toList
    yield expect(results == List(minimalNotice("ok-1"), minimalNotice("ok-2")))
  }

  test(
    "resilience: a failing archive.save drops only that id, others still succeed"
  ) {
    val ids = List("s-ok-1", "s-fail", "s-ok-2")
    for
      clientFixture <- stubClient(ids)
      archive <- stubArchive(saveFailingIds = Set("s-fail"))
      svc = makeSvc(clientFixture.client, archive)
      results <- svc.notices("query").compile.toList
    yield expect(
      results == List(minimalNotice("s-ok-1"), minimalNotice("s-ok-2"))
    )
  }

  test(
    "resilience: a failing archive.get (lookup error) drops only that id, others still succeed"
  ) {
    val ids = List("g-ok-1", "g-boom", "g-ok-2")
    for
      clientFixture <- stubClient(ids)
      plainArchive <- stubArchive()
      archive = new NoticeArchive[IO]:
        def get(publicationNumber: String): IO[Option[TedNotice]] =
          if publicationNumber == "g-boom"
          then IO.raiseError(new RuntimeException("archive lookup failed"))
          else plainArchive.get(publicationNumber)
        def save(publicationNumber: String, rawXml: String): IO[TedNotice] =
          plainArchive.save(publicationNumber, rawXml)
      svc = makeSvc(clientFixture.client, archive)
      results <- svc.notices("query").compile.toList
    yield expect(
      results == List(minimalNotice("g-ok-1"), minimalNotice("g-ok-2"))
    )
  }

  test(
    "circuit breaker: stops after N consecutive failures instead of grinding through the rest"
  ) {
    val threshold = 3
    val failing = (1 to threshold).map(n => s"fail-$n").toList
    val wouldWork = (1 to 4).map(n => s"ok-$n").toList
    val ids = failing ++ wouldWork
    for
      clientFixture <- stubClient(ids, failingIds = failing.toSet)
      archive <- stubArchive()
      svc = makeSvc(
        clientFixture.client,
        archive,
        maxConsecutiveFailures = threshold
      )
      results <- svc.notices("query").compile.toList
      fetchCalls <- clientFixture.fetchCalls
    yield expect(results.isEmpty) and
      expect(
        fetchCalls == failing
      ) // never reached wouldWork — the stream stopped right after the Nth
  }

  test(
    "circuit breaker: an occasional failure resets the streak and doesn't trip early"
  ) {
    // A failure every 3rd id, well under the threshold, should never trip the breaker.
    val threshold = 8
    val ids = (1 to 20).map(n => s"n-$n").toList
    val failingIds = ids.zipWithIndex.collect {
      case (id, i) if i % 3 == 0 => id
    }.toSet
    for
      clientFixture <- stubClient(ids, failingIds = failingIds)
      archive <- stubArchive()
      svc = makeSvc(
        clientFixture.client,
        archive,
        maxConsecutiveFailures = threshold
      )
      results <- svc.notices("query").compile.toList
      fetchCalls <- clientFixture.fetchCalls
    yield expect(
      fetchCalls == ids
    ) and // every id was attempted, nothing skipped
      expect(results.map(_ => 1).sum == ids.size - failingIds.size)
  }

  // ── Empty search ──────────────────────────────────────────────────────────

  test("empty search: produces an empty stream without crashing") {
    for
      clientFixture <- stubClient(Nil)
      archive <- stubArchive()
      svc = makeSvc(clientFixture.client, archive)
      results <- svc.notices("query").compile.toList
      fetchCalls <- clientFixture.fetchCalls
    yield expect(results.isEmpty) and expect(fetchCalls.isEmpty)
  }
