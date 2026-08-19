package io.github.khanr1
package tedscraper

import cats.effect.kernel.{Async, Ref}
import cats.effect.std.Console
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import fs2.io.net.Network
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

import io.github.khanr1.tedscraper.services.{TedNoticeService, TedSyncService}
import io.github.khanr1.tedscraper.ted.{FileNoticeArchive, TedApiClient}

/** Assembles the application graph and starts the HTTP server. */
object Program {

  // How often, at most, withCounter re-prints its in-progress line — frequent enough to feel live,
  // sparse enough not to flood a terminal (or a redirected log file) when items fly by quickly.
  private val progressPrintInterval = 250.millis

  // "%.1f".format(...) alone follows the JVM's default locale, which renders e.g. "0,3" (comma) on
  // a non-US system — Locale.ROOT pins the decimal point regardless of where this runs.
  private def seconds(d: FiniteDuration): String =
    "%.1f".formatLocal(java.util.Locale.ROOT, d.toMillis / 1000.0)

  /** Runs `fa`, then reports how long it took. Presentation only (via Console,
    * not Logger) — every phase of `make` gets wrapped in this so a slow run
    * shows *where* the time went instead of just looking hung.
    */
  private def timed[F[_]: Async: Console, A](label: String)(fa: F[A]): F[A] =
    for
      start <- Async[F].monotonic
      result <- fa
      end <- Async[F].monotonic
      _ <- Console[F].println(s"$label completed in ${seconds(end - start)}s")
    yield result

  /** Taps `stream` with a live, in-place-updating counter (`\r`, no newline) so
    * a long-running stream — paginated TED fetches, a directory walk with
    * thousands of files — shows visible progress instead of silence until it
    * finishes. Throttled to `progressPrintInterval` so fast elements don't
    * flood the terminal. Prints one final summary line (with a real newline)
    * when the stream completes, however it completes.
    */
  private def withCounter[F[_]: Async: Console, A](
      label: String
  )(stream: Stream[F, A]): Stream[F, A] =
    Stream
      .eval {
        for
          count <- Ref.of[F, Int](0)
          lastPrinted <- Ref.of[F, FiniteDuration](Duration.Zero)
          start <- Async[F].monotonic
        yield (count, lastPrinted, start)
      }
      .flatMap { case (count, lastPrinted, start) =>
        stream
          .evalTap { _ =>
            for
              n <- count.updateAndGet(_ + 1)
              now <- Async[F].monotonic
              last <- lastPrinted.get
              due = (now - last) >= progressPrintInterval
              _ <- (lastPrinted.set(now) *>
                Console[F].print(
                  s"\r$label: $n so far (${seconds(now - start)}s elapsed)"
                ))
                .whenA(due)
            yield ()
          }
          .onFinalize {
            for
              n <- count.get
              now <- Async[F].monotonic
              // Trailing spaces overwrite any longer in-progress line still on the terminal.
              _ <- Console[F].println(
                s"\r$label: $n total in ${seconds(now - start)}s                    "
              )
            yield ()
          }
      }

  private def queryFilePath[F[_]: Async]: F[Path] =
    Async[F]
      .delay(sys.env.getOrElse("TED_SYNC_QUERY_FILE", "ted-sync-query.txt"))
      .map(Path(_))

  private def readQuery[F[_]: Async: Files](path: Path): F[String] =
    def fail(reason: String): F[String] = Async[F].raiseError(
      new Exception(
        s"$reason ('$path'). Create it with your TED expert-search query " +
          s"(e.g. the query text from https://ted.europa.eu 's advanced search), or set " +
          s"TED_SYNC_QUERY_FILE to point elsewhere."
      )
    )
    Files[F].exists(path).flatMap {
      case true =>
        Files[F].readUtf8(path).compile.string.map(_.trim).flatMap {
          case "" => fail("Search query file is empty")
          case q  => q.pure[F]
        }
      case false => fail("Search query file not found")
    }

  /** Fetches any notices matching the configured query into `dataDir`,
    * archiving each one permanently, before falling through to the unchanged
    * local-directory parse + CSV write. Nothing here is allowed to abort the
    * run: a missing query file, a network failure, or any other error during
    * this step is logged as a warning and swallowed, so `Program.make` still
    * falls through to parsing whatever's on disk — including a bare local
    * directory with no TED sync configured at all, exactly like before this
    * feature existed.
    */
  private def syncFromTed[F[_]: Async: Files: Network: Logger: Console](
      dataDir: Path
  ): F[Unit] =
    val attempt =
      for
        queryPath <- queryFilePath[F]
        query <- readQuery[F](queryPath)
        // Files[F].writeUtf8 doesn't create missing parent directories on its own; without this,
        // a not-yet-created dataDir would fail every single archive write.
        _ <- Files[F].createDirectories(dataDir)
        _ <- EmberClientBuilder.default[F].build.use { httpClient =>
          val client = TedApiClient[F](httpClient)
          val archive = FileNoticeArchive[F](dataDir)
          // TedSyncService.notices already logs each notice by id as it's archived or
          // reused (distinguishing a fresh fetch from an already-archived hit) — nothing
          // to add here, just consume the stream.
          withCounter("Syncing from TED") {
            TedSyncService.make[F](client, archive).notices(query)
          }.compile.drain
        }
      yield ()
    attempt.attempt.flatMap {
      case Right(_) => Async[F].unit
      case Left(err) =>
        Logger[F].warn(err)(
          "Skipping TED sync (continuing with local files only)"
        )
    }

  /** Bootstraps all modules and runs the server until the effect is canceled.
    */
  def make[F[_]: Console: Async: Files: Network: Logger]: F[Unit] =
    timed("Total") {
      for
        _ <- Console[F].println("Starting TED Scraper...")
        _ <- Console[F].println("Enter the path where the notice are stored:")
        path <- Console[F].readLine
        dataDir = Path(path)
        _ <- Console[F].println("TED sync...")
        _ <- timed("TED sync")(syncFromTed[F](dataDir))
        _ <- Console[F].println("Loading & CSV write...")
        tedRepo = TedXmlRepository.make[F](path)
        _ <- timed("Loading & CSV write") {
          withCounter("Building CSV") {
            TedNoticeService
              .make[F](
                tedRepo.r208,
                tedRepo.r209,
                tedRepo.eforms
              )
              .toCSV
          }
            .map(_ + "\n")
            .through(Files[F].writeUtf8(Path("TedNotice.csv")))
            .compile
            .drain
        }
        _ <- Console[F].println("CSV written to TedNotice.csv")
      yield ()
    }
}
