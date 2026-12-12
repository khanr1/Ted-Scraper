package io.github.khanr1.tedscraper
package services

import cats.effect.kernel.Temporal
import cats.syntax.all.*
import fs2.Stream
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

import io.github.khanr1.tedscraper.repositories.{UsAwardArchive, UsAwardRef, UsaSpendingClient}
import io.github.khanr1.tedscraper.usaspending.UsAward

trait UsaSyncService[F[_]]:
  /** Brings the archive up to date for `keywords` and emits every award matched. */
  def awards(keywords: List[String]): Stream[F, UsAward]

object UsaSyncService:

  // USAspending publishes no request limit. Fetches are sequential with a short pause all the
  // same: a cold run is a few thousand requests to a public service.
  private val defaultFetchDelay = 300.millis

  // Same reasoning as TedSyncService: a run of nothing but failures is an outage, not a bad record.
  private val defaultMaxConsecutiveFailures = 10

  /** Archive first, like the TED sync, with one difference: a contract changes after it is
    * signed (modifications), so an archived award is fetched again — and replaced — when the
    * search reports a later modification date than the archived record has. An archived record
    * that can no longer be read is fetched again too.
    */
  def make[F[_]: Temporal: Logger](
      client: UsaSpendingClient[F],
      archive: UsAwardArchive[F],
      fetchDelay: FiniteDuration = defaultFetchDelay,
      maxConsecutiveFailures: Int = defaultMaxConsecutiveFailures
  ): UsaSyncService[F] =
    new UsaSyncService[F]:
      // Both dates start with yyyy-mm-dd, which compares as text.
      private def modifiedSince(ref: UsAwardRef, archived: UsAward): Boolean =
        ref.lastModified.take(10) > archived.lastModified.take(10)

      private def fetch(ref: UsAwardRef): F[Either[Throwable, UsAward]] =
        client
          .fetchAward(ref.awardId)
          .flatMap(archive.save(ref.awardId, _))
          .attempt
          .flatTap {
            case Right(_) => Logger[F].info(s"Award '${ref.awardId}' fetched and archived")
            case Left(_)  => Temporal[F].unit
          } <* Temporal[F].sleep(fetchDelay)

      def awards(keywords: List[String]): Stream[F, UsAward] =
        client
          .search(keywords)
          .evalMapAccumulate(0) { (consecutiveFailures, ref) =>
            archive
              .get(ref.awardId)
              .attempt
              .map(_.toOption.flatten)
              .flatMap {
                case Some(archived) if !modifiedSince(ref, archived) =>
                  archived.asRight[Throwable].pure[F]
                case _ => fetch(ref)
              }
              .flatMap {
                case Right(award) => (0, award.some).pure[F]
                case Left(err) =>
                  val failuresNow = consecutiveFailures + 1
                  val log =
                    if failuresNow >= maxConsecutiveFailures then
                      Logger[F].error(err)(
                        s"Aborting USAspending sync after $failuresNow consecutive failures"
                      )
                    else
                      Logger[F].warn(err)(
                        s"Dropping award '${ref.awardId}' after a sync failure ($failuresNow consecutive)"
                      )
                  log.as((failuresNow, none[UsAward]))
              }
          }
          .takeThrough { case (failures, _) => failures < maxConsecutiveFailures }
          .collect { case (_, Some(award)) => award }
