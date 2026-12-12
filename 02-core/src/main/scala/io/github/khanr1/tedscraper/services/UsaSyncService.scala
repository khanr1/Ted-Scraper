package io.github.khanr1.tedscraper
package services

import cats.effect.kernel.Temporal
import cats.syntax.all.*
import fs2.Stream
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

import io.github.khanr1.tedscraper.repositories.{
  UsAwardArchive,
  UsAwardRef,
  UsGrantArchive,
  UsRecordArchive,
  UsSubawardArchive,
  UsaSpendingClient
}
import io.github.khanr1.tedscraper.usaspending.{UsAward, UsGrant, UsSubaward}

trait UsaSyncService[F[_]]:
  /** Brings the contract archive up to date for `keywords` and emits every contract matched. */
  def awards(keywords: List[String]): Stream[F, UsAward]

  /** Brings the grant archive up to date for `keywords` and emits every grant matched. */
  def grants(keywords: List[String]): Stream[F, UsGrant]

  /** Replaces the archived subawards of every prime award the search for `keywords` returns,
    * and returns the subawards found.
    */
  def subawards(keywords: List[String]): F[List[UsSubaward]]

object UsaSyncService:

  // USAspending publishes no request limit. Fetches are sequential with a short pause all the
  // same: a cold run is a few thousand requests to a public service.
  private val defaultFetchDelay = 300.millis

  // Same reasoning as TedSyncService: a run of nothing but failures is an outage, not a bad record.
  private val defaultMaxConsecutiveFailures = 10

  /** Archive first, like the TED sync, with one difference: an award changes after it is
    * signed (modifications), so an archived award is fetched again — and replaced — when the
    * search reports a later modification date than the archived record has. An archived record
    * that can no longer be read is fetched again too. Contracts and grants work the same way.
    *
    * Subawards cannot be fetched one by one and carry no modification date: the search rows are
    * all there is. They are archived only once the whole search has come through, so a search
    * that fails half-way never replaces a complete file by a partial one.
    */
  def make[F[_]: Temporal: Logger](
      client: UsaSpendingClient[F],
      archive: UsAwardArchive[F],
      grantArchive: UsGrantArchive[F],
      subawardArchive: UsSubawardArchive[F],
      fetchDelay: FiniteDuration = defaultFetchDelay,
      maxConsecutiveFailures: Int = defaultMaxConsecutiveFailures
  ): UsaSyncService[F] =
    new UsaSyncService[F]:
      private def fetch[A](ref: UsAwardRef, into: UsRecordArchive[F, A]): F[Either[Throwable, A]] =
        client
          .fetchAward(ref.awardId)
          .flatMap(into.save(ref.awardId, _))
          .attempt
          .flatTap {
            case Right(_) => Logger[F].info(s"Award '${ref.awardId}' fetched and archived")
            case Left(_)  => Temporal[F].unit
          } <* Temporal[F].sleep(fetchDelay)

      // Both dates start with yyyy-mm-dd, which compares as text.
      private def sync[A](
          refs: Stream[F, UsAwardRef],
          into: UsRecordArchive[F, A],
          lastModified: A => String
      ): Stream[F, A] =
        refs
          .evalMapAccumulate(0) { (consecutiveFailures, ref) =>
            into
              .get(ref.awardId)
              .attempt
              .map(_.toOption.flatten)
              .flatMap {
                case Some(archived) if ref.lastModified.take(10) <= lastModified(archived).take(10) =>
                  archived.asRight[Throwable].pure[F]
                case _ => fetch(ref, into)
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
                  log.as((failuresNow, none[A]))
              }
          }
          .takeThrough { case (failures, _) => failures < maxConsecutiveFailures }
          .collect { case (_, Some(award)) => award }

      def awards(keywords: List[String]): Stream[F, UsAward] =
        sync(client.search(keywords), archive, _.lastModified)

      def grants(keywords: List[String]): Stream[F, UsGrant] =
        sync(client.searchGrants(keywords), grantArchive, _.lastModified)

      def subawards(keywords: List[String]): F[List[UsSubaward]] =
        client.searchSubawards(keywords).compile.toVector.flatMap { rows =>
          rows
            .groupBy(_.primeAwardId)
            .toList
            .sortBy(_._1)
            .flatTraverse { (primeAwardId, ofPrime) =>
              subawardArchive.save(primeAwardId, ofPrime.map(_.rawJson).toList).handleErrorWith { err =>
                Logger[F]
                  .warn(err)(s"Subawards of '$primeAwardId' not archived")
                  .as(List.empty[UsSubaward])
              }
            }
        }
