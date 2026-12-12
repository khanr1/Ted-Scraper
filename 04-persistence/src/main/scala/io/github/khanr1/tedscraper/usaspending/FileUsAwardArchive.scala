package io.github.khanr1.tedscraper
package usaspending

import cats.effect.kernel.Async
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import org.typelevel.log4cats.Logger

import io.github.khanr1.tedscraper.repositories.UsAwardArchive

/** `UsAwardArchive[F]` backed by a local directory: one `<award id>.json` per award, holding the
  * record exactly as USAspending served it. `save` replaces an earlier copy — a contract is
  * modified over time, and USAspending keeps the history of those modifications itself.
  */
final class FileUsAwardArchive[F[_]: Async: Files: Logger](dir: Path) extends UsAwardArchive[F]:

  private def pathFor(awardId: String): F[Path] =
    if FileUsAwardArchive.isValidId(awardId) then (dir / s"$awardId.json").pure[F]
    else Async[F].raiseError(new IllegalArgumentException(s"Not a valid USAspending award id: '$awardId'"))

  private def read(path: Path): F[UsAward] =
    Files[F].readUtf8(path).compile.string.flatMap { raw =>
      UsAwardJson.decode(raw) match
        case Right(award) => award.pure[F]
        case Left(reason) => Async[F].raiseError(new Exception(s"Could not read award file '$path': $reason"))
    }

  def get(awardId: String): F[Option[UsAward]] =
    pathFor(awardId).flatMap { path =>
      Files[F].exists(path).flatMap {
        case true  => read(path).map(_.some)
        case false => none[UsAward].pure[F]
      }
    }

  // Decoded before it is written: a response that is not an award record never replaces a good file.
  def save(awardId: String, rawJson: String): F[UsAward] =
    pathFor(awardId).flatMap { path =>
      UsAwardJson.decode(rawJson) match
        case Left(reason) =>
          Async[F].raiseError(new Exception(s"USAspending record for '$awardId' not usable: $reason"))
        case Right(award) =>
          Stream.emit(rawJson).through(Files[F].writeUtf8(path)).compile.drain.as(award)
    }

  /** Every readable award file of the directory, by file name. A file that cannot be read is
    * skipped with a warning; a directory that does not exist holds no award.
    */
  def all: Stream[F, UsAward] =
    Stream.eval(Files[F].exists(dir)).flatMap {
      case false => Stream.empty
      case true =>
        Stream
          .eval(Files[F].list(dir).filter(_.extName == ".json").compile.toVector)
          .flatMap(paths => Stream.emits(paths.sortBy(_.fileName.toString)))
          .evalMap(path => read(path).attempt.map(path -> _))
          .evalMapFilter {
            case (_, Right(award)) => award.some.pure[F]
            case (path, Left(err)) =>
              Logger[F].warn(s"Skipping '${path.fileName}': ${err.getMessage}").as(none[UsAward])
          }
    }

object FileUsAwardArchive:
  // The id becomes a file name and a URL segment: letters, digits, `_`, `-` and `.` only.
  private val validId = "^CONT_(AWD|IDV)_[A-Za-z0-9_.-]+$".r

  def isValidId(awardId: String): Boolean = validId.matches(awardId)
