package io.github.khanr1
package tedscraper

import cats.effect.kernel.Async
import cats.effect.std.Console
import cats.syntax.all.*
import fs2.io.file.{Files, Path}
import io.github.khanr1.tedscraper.services.TedNoticeService

/** Assembles the application graph and starts the HTTP server. */
object Program {

  /** Bootstraps all modules and runs the server until the effect is canceled.
    */
  def make[F[_]: Console: Async: org.typelevel.log4cats.Logger]: F[Unit] =
    for
      _ <- Console[F].println("Starting TED Scraper...")
      _ <- Console[F].println("Enter the path where the notice are stored:")
      path <- Console[F].readLine
      _ <- Console[F].println("Loading repositories...")
      tedRepo = TedXmlRepository.make[F](path)
      _ <- TedNoticeService
        .make[F](
          tedRepo.r208,
          tedRepo.r209,
          tedRepo.eforms
        )
        .toCSV
        .map(_ + "\n")
        .through(Files[F].writeUtf8(Path("TedNotice.csv")))
        .compile
        .drain
      _ <- Console[F].println("CSV written to TedNotice.csv")
    yield ()
}
