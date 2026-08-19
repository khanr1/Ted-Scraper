package io.github.khanr1.tedscraper
package ted

import cats.effect.kernel.Async
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}

import io.github.khanr1.tedscraper.repositories.NoticeArchive
import io.github.khanr1.tedscraper.TedXmlRepository.TedFormat

/** `NoticeArchive[F]` backed by a local directory. Notices are written to disk
  * before parsing so format-detection/parsing can reuse
  * `TedXmlRepository.detectFormat` and the existing r208/r209/eforms parsers
  * completely unchanged. Callers (`TedSyncService`) treat what's written here
  * as permanent, not a cache — checking `get` before ever calling `save` —
  * since TED only keeps notices publicly fetchable for 10 years; this becomes
  * the only durable copy after that.
  */
final class FileNoticeArchive[F[_]: Async: Files](dataDir: Path)
    extends NoticeArchive[F]:

  // Defense in depth: TedApiClient already validates this shape before a publicationNumber ever
  // reaches here, but NoticeArchive is a general interface — guard the filesystem-path boundary
  // itself too, rather than trusting every future caller to have validated upstream.
  private val validPublicationNumber = "^[0-9]+-[0-9]+$".r

  // F[Path], not Path: an invalid id must fail as a normal effect (catchable by callers'
  // .attempt, e.g. TedSyncService), not throw synchronously before any F value even exists.
  private def pathFor(publicationNumber: String): F[Path] =
    publicationNumber match
      case validPublicationNumber() =>
        (dataDir / s"$publicationNumber.xml").pure[F]
      case other =>
        Async[F].raiseError(
          new IllegalArgumentException(
            s"Not a valid TED publication number: '$other'"
          )
        )

  // Cleans up on failure regardless of caller (get, on a pre-existing/corrupted file — e.g. left
  // behind by a killed prior run — or save, on a freshly-fetched-but-unparseable response): a file
  // that can't be parsed must not be left behind, or every future run would find it via `get`, fail
  // to reparse it identically forever, and never retry the fetch.
  private def parseFile(publicationNumber: String, path: Path): F[TedNotice] =
    val parsed =
      Async[F].blocking(TedXmlRepository.detectFormat(path)).flatMap {
        case Some(TedFormat.R208) =>
          Async[F]
            .blocking(r208.parser.XmlParser.parse(path.toNioPath.toFile))
            .flatMap {
              case Right(n) => TedNotice.R208(n).pure[F]
              case Left(e) =>
                Async[F].raiseError(
                  new Exception(
                    s"r208 parse failed for $publicationNumber: ${e.message}"
                  )
                )
            }
        case Some(TedFormat.R209) =>
          Async[F]
            .blocking(r209.parser.XmlParser.parse(path.toNioPath.toFile))
            .flatMap {
              case Right(n) => TedNotice.R209(n).pure[F]
              case Left(e) =>
                Async[F].raiseError(
                  new Exception(
                    s"r209 parse failed for $publicationNumber: ${e.message}"
                  )
                )
            }
        case Some(TedFormat.EForms) =>
          Async[F]
            .blocking(
              eforms.parser.EFormsXmlParser.parse(path.toNioPath.toFile)
            )
            .flatMap {
              case Right(n) => TedNotice.EForms(n).pure[F]
              case Left(e) =>
                Async[F].raiseError(
                  new Exception(
                    s"eforms parse failed for $publicationNumber: ${e.message}"
                  )
                )
            }
        case None =>
          Async[F].raiseError(
            new Exception(
              s"Could not detect notice format for $publicationNumber"
            )
          )
      }
    parsed.onError { case _ => Files[F].deleteIfExists(path).void }

  def get(publicationNumber: String): F[Option[TedNotice]] =
    pathFor(publicationNumber).flatMap { path =>
      Files[F].exists(path).flatMap {
        case true  => parseFile(publicationNumber, path).map(_.some)
        case false => none[TedNotice].pure[F]
      }
    }

  def save(publicationNumber: String, rawXml: String): F[TedNotice] =
    pathFor(publicationNumber).flatMap { path =>
      Stream
        .emit(rawXml)
        .through(Files[F].writeUtf8(path))
        .compile
        .drain >> parseFile(publicationNumber, path)
    }
