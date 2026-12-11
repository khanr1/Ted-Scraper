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

import io.github.khanr1.tedscraper.services.{AwardsTable, TedNoticeService, TedSyncService}
import io.github.khanr1.tedscraper.ted.{FileNoticeArchive, TedApiClient}

/** The whole application run: prepare the workspace in the launch folder, sync
  * notices from TED into it, then parse everything there into the raw CSV
  * (TedNotice.csv) and the analysis file derived from it (TedAwards.csv).
  */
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

  val dataDirName = "datadir"
  val queryFileName = "ted-sync-query.txt"
  val outputFileName = "TedNotice.csv"
  val awardsFileName = "TedAwards.csv"
  val aliasFileName = "vendor-aliases.csv"

  // Bundled in the jar (05-main/src/main/resources): the query and the vendor names a fresh
  // installation starts with, and the exchange rates used for TedAwards.csv.
  private val defaultQueryResource = "default-ted-sync-query.txt"
  private val defaultAliasResource = "default-vendor-aliases.csv"
  private val ratesResource = "ecb-yearly-rates.csv"

  /** Where a run reads and writes. Everything lives in the folder the program
    * was launched from, so a packaged copy needs no configuration.
    */
  final case class Workspace(
      dataDir: Path,
      queryFile: Path,
      output: Path,
      aliasFile: Path,
      awards: Path
  )

  private def resource[F[_]: Async](name: String): F[String] =
    Async[F].blocking {
      scala.util
        .Using(scala.io.Source.fromResource(name)(using scala.io.Codec.UTF8))(_.mkString)
        .get
    }

  private def defaultQuery[F[_]: Async]: F[String] = resource[F](defaultQueryResource).map(_.trim)

  /** Makes sure `base` holds a data directory, a query file and a vendor-alias
    * file, creating whichever is missing — the two files with their bundled
    * defaults. Anything already there is left untouched, so an edited query,
    * edited vendor names or an existing archive are never overwritten. `queryOverride` (the
    * TED_SYNC_QUERY_FILE environment variable in production) points the run
    * at another query file, in which case none is created in `base`.
    */
  def ensureWorkspace[F[_]: Async: Files: Console](
      base: Path,
      queryOverride: Option[Path] = None
  ): F[Workspace] =
    val dataDir = base / dataDirName
    val queryFile = queryOverride.getOrElse(base / queryFileName)
    def report(what: String, path: Path, created: Boolean): F[Unit] =
      Console[F].println(
        s"$what: ${path.absolute} (${if created then "created" else "found"})"
      )
    for
      hadDir <- Files[F].exists(dataDir)
      _ <- Files[F].createDirectories(dataDir).unlessA(hadDir)
      _ <- report("Data directory", dataDir, !hadDir)
      hadQuery <- Files[F].exists(queryFile)
      create = !hadQuery && queryOverride.isEmpty
      _ <- defaultQuery[F]
        .flatMap { q =>
          Stream.emit(q + "\n").through(Files[F].writeUtf8(queryFile)).compile.drain
        }
        .whenA(create)
      _ <- report("Query file", queryFile, create)
      aliasFile = base / aliasFileName
      hadAliases <- Files[F].exists(aliasFile)
      _ <- resource[F](defaultAliasResource)
        .flatMap(a => Stream.emit(a).through(Files[F].writeUtf8(aliasFile)).compile.drain)
        .unlessA(hadAliases)
      _ <- report("Vendor names", aliasFile, !hadAliases)
    yield Workspace(dataDir, queryFile, base / outputFileName, aliasFile, base / awardsFileName)

  private def queryOverrideFromEnv[F[_]: Async]: F[Option[Path]] =
    Async[F].delay(sys.env.get("TED_SYNC_QUERY_FILE").filter(_.nonEmpty).map(Path(_)))

  private def readQuery[F[_]: Async: Files](path: Path): F[String] =
    def fail(reason: String): F[String] = Async[F].raiseError(
      new Exception(
        s"$reason ('$path'). Put your TED expert-search query in it " +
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
    * falls through to parsing whatever's on disk. `dataDir` already exists:
    * `ensureWorkspace` created it.
    */
  private def syncFromTed[F[_]: Async: Files: Network: Logger: Console](
      ws: Workspace
  ): F[Unit] =
    val dataDir = ws.dataDir
    val attempt =
      for
        query <- readQuery[F](ws.queryFile)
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

  private def writeLines[F[_]: Async: Files](path: Path, lines: Seq[String]): F[Unit] =
    Stream.emits(lines).map(_ + "\n").through(Files[F].writeUtf8(path)).compile.drain

  /** Parses every notice in the workspace's data directory into the output CSV
    * (header only when the directory holds no notice yet), then derives the
    * awards file from those rows with the workspace's vendor names and the
    * bundled exchange rates. The raw CSV is written first and as is.
    */
  def exportCsv[F[_]: Async: Files: Logger: Console](ws: Workspace): F[Unit] =
    val tedRepo = TedXmlRepository.make[F](ws.dataDir.toString)
    for
      lines <- withCounter("Building CSV") {
        TedNoticeService
          .make[F](tedRepo.r208, tedRepo.r209, tedRepo.eforms)
          .toCSV
      }.compile.toVector
      _ <- writeLines[F](ws.output, lines)
      hasAliases <- Files[F].exists(ws.aliasFile)
      aliasText <- if hasAliases then Files[F].readUtf8(ws.aliasFile).compile.string else "".pure[F]
      ratesText <- resource[F](ratesResource)
      awards = AwardsTable.build(
        lines.drop(1),
        AwardsTable.VendorAliases.parse(aliasText.linesIterator.toSeq),
        AwardsTable.Rates.parse(ratesText.linesIterator.toSeq)
      )
      _ <- writeLines[F](ws.awards, AwardsTable.header +: awards)
    yield ()

  /** One full run in the folder the program was launched from: create the data
    * directory and the query file if they are missing, sync from TED, export.
    */
  def make[F[_]: Console: Async: Files: Network: Logger]: F[Unit] =
    timed("Total") {
      for
        _ <- Console[F].println("Starting TED Scraper...")
        base <- Files[F].currentWorkingDirectory
        queryOverride <- queryOverrideFromEnv[F]
        ws <- ensureWorkspace[F](base, queryOverride)
        _ <- Console[F].println("TED sync...")
        _ <- timed("TED sync")(syncFromTed[F](ws))
        _ <- Console[F].println("Loading & CSV write...")
        _ <- timed("Loading & CSV write")(exportCsv[F](ws))
        _ <- Console[F].println(s"CSV written to ${ws.output.absolute}")
        _ <- Console[F].println(s"Awards written to ${ws.awards.absolute}")
      yield ()
    }
}
