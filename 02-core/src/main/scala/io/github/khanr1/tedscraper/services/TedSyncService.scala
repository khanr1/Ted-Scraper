package io.github.khanr1.tedscraper
package services

import cats.effect.kernel.Temporal
import cats.syntax.all.*
import fs2.Stream
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

import io.github.khanr1.tedscraper.repositories.{NoticeArchive, TedClient}

trait TedSyncService[F[_]]:
  def notices(query: String): Stream[F, TedNotice]

object TedSyncService:

  // TED's published fair-use policy (ted.europa.eu/en/simap/developers-corner-for-reusers) caps
  // per-notice downloads at 600 per 6 minutes from one IP — a sustained rate of 100/minute, i.e. one
  // every 600ms. 700ms keeps a small margin under that so most fetches succeed on the first try;
  // TedApiClient.fetchXml also retries with backoff on 429, since even correct pacing can't fully
  // rule out hitting the limit (a burst just before this run started still counts against the same
  // rolling window).
  private val defaultFetchDelay = 700.millis

  // If this many notices in a row fail completely (TedApiClient.fetchXml already retried and gave
  // up), stop the sync instead of grinding through however many are left. A single bad notice (a
  // format the parsers reject, one flaky request) resets this counter back to 0 on the very next
  // success, so this only trips on a sustained run of nothing but failures — the shape of a genuine
  // outage or a rate-limit wall, where continuing just adds load to an endpoint already refusing us.
  private val defaultMaxConsecutiveFailures = 10

  /** Fetches notices matching `query`, archiving each one and reusing the
    * archived copy on later runs instead of re-fetching it — published TED
    * notices are immutable once issued (corrections arrive as separate,
    * new-publication-number notices), so anything already archived can only
    * ever contain the same bytes.
    */
  def make[F[_]: Temporal: Logger](
      client: TedClient[F],
      archive: NoticeArchive[F],
      fetchDelay: FiniteDuration = defaultFetchDelay,
      maxConsecutiveFailures: Int = defaultMaxConsecutiveFailures
  ): TedSyncService[F] =
    new TedSyncService[F]:
      def notices(query: String): Stream[F, TedNotice] =
        // Sequential, not parEvalMapUnordered like TedXmlRepository's local-file walk: this hits a
        // rate-limited external API, not the filesystem, so no unbounded concurrent fetching here.
        client
          .search(query)
          .evalMapAccumulate(0) { (consecutiveFailures, id) =>
            // .attempt right after the fetch, before the throttle: `fa <* sleep` would skip the
            // sleep entirely when fa fails (flatMap/productL short-circuits on error), which meant
            // failed fetches weren't being paced at all — only successful ones were. Attempting first
            // turns the fetch into a value that can't itself fail, so the sleep always runs after a
            // real network attempt, whichever way it went. Archive hits skip the throttle entirely —
            // they never touch the network, so there's nothing to pace.
            archive
              .get(id)
              .attempt
              .flatMap {
                case Right(Some(notice)) =>
                  Logger[F]
                    .info(s"Notice '$id' already archived")
                    .as(notice.asRight[Throwable])
                case Right(None) =>
                  client
                    .fetchXml(id)
                    .flatMap(archive.save(id, _))
                    .attempt
                    .flatTap {
                      case Right(_) =>
                        Logger[F].info(s"Notice '$id' fetched and archived")
                      case Left(_) => Temporal[F].unit
                    } <* Temporal[F].sleep(fetchDelay)
                case Left(err) => err.asLeft[TedNotice].pure[F]
              }
              .flatMap {
                case Right(notice) => (0, notice.some).pure[F]
                case Left(err) =>
                  val failuresNow = consecutiveFailures + 1
                  // One bad notice (network hiccup, a format the parsers reject) shouldn't take down
                  // the rest of the run, so it's dropped rather than aborting immediately —
                  // NoticeArchive.save cleans up its own failed writes, so a dropped notice is retried
                  // fresh on the next run rather than failing identically forever. It's still logged
                  // (rather than silently swallowed): if every notice starts failing the same way,
                  // that must be visible instead of looking indistinguishable from a slow-but-working
                  // sync — see maxConsecutiveFailures above for what happens once it's clearly not one
                  // bad notice but everything failing the same way.
                  val log =
                    if failuresNow >= maxConsecutiveFailures then
                      Logger[F].error(err)(
                        s"Aborting TED sync after $failuresNow consecutive failures — every request is " +
                          "being rejected right now. Check the underlying error above: a 429 means the " +
                          "per-IP fair-use limit is exhausted and the fix is to wait rather than re-run " +
                          "immediately; anything else is more likely a bug on our side than a rate limit."
                      )
                    else
                      Logger[F].warn(err)(
                        s"Dropping notice '$id' after a sync failure ($failuresNow consecutive)"
                      )
                  log.as((failuresNow, none[TedNotice]))
              }
          }
          // takeThrough, not takeWhile: the element that pushes the count to the threshold is still
          // processed and logged (the error above), it just stops anything after it.
          .takeThrough { case (failures, _) =>
            failures < maxConsecutiveFailures
          }
          .collect { case (_, Some(notice)) => notice }
