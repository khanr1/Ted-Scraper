package io.github.khanr1.tedscraper
package usaspending

import cats.effect.kernel.Async
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import io.circe.Json
import io.circe.parser
import org.typelevel.log4cats.Logger

import io.github.khanr1.tedscraper.repositories.{
  UsAwardArchive,
  UsGrantArchive,
  UsRecordArchive,
  UsSubawardArchive
}

/** `UsRecordArchive[F, A]` backed by a local directory: one `<award id>.json` per award, holding
  * the record exactly as USAspending served it. `save` replaces an earlier copy — an award is
  * modified over time, and USAspending keeps the history of those modifications itself.
  */
final class FileUsRecordArchive[F[_]: Async: Files: Logger, A](
    dir: Path,
    decode: String => Either[String, A]
) extends UsRecordArchive[F, A]:

  private def pathFor(awardId: String): F[Path] =
    if FileUsAwardArchive.isValidId(awardId) then (dir / s"$awardId.json").pure[F]
    else Async[F].raiseError(new IllegalArgumentException(s"Not a valid USAspending award id: '$awardId'"))

  private def read(path: Path): F[A] =
    Files[F].readUtf8(path).compile.string.flatMap { raw =>
      decode(raw) match
        case Right(award) => award.pure[F]
        case Left(reason) => Async[F].raiseError(new Exception(s"Could not read award file '$path': $reason"))
    }

  def get(awardId: String): F[Option[A]] =
    pathFor(awardId).flatMap { path =>
      Files[F].exists(path).flatMap {
        case true  => read(path).map(_.some)
        case false => none[A].pure[F]
      }
    }

  // Decoded before it is written: a response that is not an award record never replaces a good file.
  def save(awardId: String, rawJson: String): F[A] =
    pathFor(awardId).flatMap { path =>
      decode(rawJson) match
        case Left(reason) =>
          Async[F].raiseError(new Exception(s"USAspending record for '$awardId' not usable: $reason"))
        case Right(award) =>
          Files[F].createDirectories(dir) *>
            Stream.emit(rawJson).through(Files[F].writeUtf8(path)).compile.drain.as(award)
    }

  /** Every readable award file of the directory, by file name. A file that cannot be read is
    * skipped with a warning; a directory that does not exist holds no award.
    */
  def all: Stream[F, A] =
    FileUsAwardArchive.jsonFiles(dir).evalMap(path => read(path).attempt.map(path -> _)).evalMapFilter {
      case (_, Right(award)) => award.some.pure[F]
      case (path, Left(err)) =>
        Logger[F].warn(s"Skipping '${path.fileName}': ${err.getMessage}").as(none[A])
    }

/** The archive of contracts: `<dir>/<award id>.json`. */
object FileUsAwardArchive:
  // The id becomes a file name and a URL segment: letters, digits, `_`, `-` and `.` only.
  // `CONT_…` is a contract, `ASST_…` an assistance award (a grant).
  private val validId = "^(CONT_(AWD|IDV)|ASST_(NON|AGG))_[A-Za-z0-9_.-]+$".r

  def isValidId(awardId: String): Boolean = validId.matches(awardId)

  def apply[F[_]: Async: Files: Logger](dir: Path): UsAwardArchive[F] =
    new FileUsRecordArchive[F, UsAward](dir, UsAwardJson.decode(_: String))

  /** The `.json` files directly in `dir`, by name; none when the directory does not exist. */
  private[usaspending] def jsonFiles[F[_]: Async: Files](dir: Path): Stream[F, Path] =
    Stream.eval(Files[F].exists(dir)).flatMap {
      case false => Stream.empty
      case true =>
        Stream
          .eval(Files[F].list(dir).filter(_.extName == ".json").compile.toVector)
          .flatMap(paths => Stream.emits(paths.sortBy(_.fileName.toString)))
    }

/** The archive of grants: the same records as contracts, in a directory of their own. */
object FileUsGrantArchive:
  def apply[F[_]: Async: Files: Logger](dir: Path): UsGrantArchive[F] =
    new FileUsRecordArchive[F, UsGrant](dir, UsGrantJson.decode(_: String))

/** `UsSubawardArchive[F]` backed by a local directory: one `<prime award id>.json` per prime
  * award, a JSON array of the subaward rows found under it, each exactly as the search served it.
  */
final class FileUsSubawardArchive[F[_]: Async: Files: Logger](dir: Path) extends UsSubawardArchive[F]:

  private def decodeRows(rows: List[Json]): Either[String, List[UsSubaward]] =
    rows.traverse(UsSubawardJson.decode(_: Json))

  // Rows that are equal in every field are one record served twice.
  def save(primeAwardId: String, rawRows: List[String]): F[List[UsSubaward]] =
    val decoded =
      for
        _ <- Either.cond(
          FileUsAwardArchive.isValidId(primeAwardId),
          (),
          s"not a valid USAspending award id: '$primeAwardId'"
        )
        rows <- rawRows.distinct.traverse(raw => parser.parse(raw).left.map(e => s"not JSON: ${e.message}"))
        subawards <- decodeRows(rows)
        _ <- Either.cond(
          subawards.forall(_.primeAwardId == primeAwardId),
          (),
          s"rows of another prime award than '$primeAwardId'"
        )
      yield (Json.fromValues(rows).noSpaces, subawards)
    decoded match
      case Left(reason) => Async[F].raiseError(new Exception(s"Subaward rows not usable: $reason"))
      case Right((content, subawards)) =>
        Files[F].createDirectories(dir) *>
          Stream.emit(content).through(Files[F].writeUtf8(dir / s"$primeAwardId.json")).compile.drain.as(subawards)

  private def read(path: Path): F[List[UsSubaward]] =
    Files[F].readUtf8(path).compile.string.flatMap { raw =>
      parser
        .parse(raw)
        .left
        .map(e => s"not JSON: ${e.message}")
        .flatMap(_.asArray.toRight("not a list of subaward rows"))
        .flatMap(rows => decodeRows(rows.toList)) match
        case Right(subawards) => subawards.pure[F]
        case Left(reason) => Async[F].raiseError(new Exception(s"Could not read subaward file '$path': $reason"))
    }

  def all: Stream[F, UsSubaward] =
    FileUsAwardArchive.jsonFiles(dir).evalMap(path => read(path).attempt.map(path -> _)).flatMap {
      case (_, Right(subawards)) => Stream.emits(subawards)
      case (path, Left(err)) =>
        Stream.exec(Logger[F].warn(s"Skipping '${path.fileName}': ${err.getMessage}"))
    }
