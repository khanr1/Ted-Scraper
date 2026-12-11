package io.github.khanr1.tedscraper
package services

import fs2.Stream

/** Fills the `procedure_id` CSV column (the last one at this stage; `category` is appended after
  * it by [[MarketCategory]]), so that every notice of one procurement procedure
  * carries the same value. Only TED's official links are used — no matching on names or titles:
  *
  *   - eForms: BT-04 Procedure Identifier (`cbc:ContractFolderID`), a UUID shared by all notices
  *     of a procedure. The eForms service writes it itself; such rows are left untouched.
  *   - Legacy R2.0.8 / R2.0.9 have no procedure identifier. Their only official link is the
  *     reference to the previous publication (`ref_notice_number`). Notices connected by such
  *     references (A ← B ← C) form one group. The group takes the UUID of the earliest eForms
  *     notice in it, if any, else the publication number of its earliest notice — which may be a
  *     referenced notice that is not in the CSV. A notice with no link gets its own number.
  *
  * Linking needs every row at once, so the stream is buffered in memory (a few thousand rows).
  */
object ProcedureLinker:

  // Column positions in the shared CSV schema (see the *Services headers).
  private val NoticeIdCol = 1
  private val PublicationDateCol = 3
  private val RefNoticeCol = 32

  private val ojs = """(\d{4})/S\s*\d+-0*(\d+)""".r
  private val pub = """0*(\d+)-(\d{4})""".r

  /** `2015/S 239-433753`, `0433753-2015` and `433753-2015` all become `433753-2015`. */
  def normalise(ref: String): Option[String] = ref.trim match
    case ojs(year, number) => Some(s"$number-$year")
    case pub(number, year) => Some(s"$number-$year")
    case _                 => None

  private def sortKey(id: String): (Int, Long, String) = id match
    case pub(number, year) => (year.toInt, number.toLong, id)
    case _                 => (Int.MaxValue, Long.MaxValue, id)

  private[services] def fields(line: String): Vector[String] =
    val out = Vector.newBuilder[String]
    val sb = new StringBuilder
    var quoted = false
    var i = 0
    while i < line.length do
      val c = line(i)
      if quoted then
        if c == '"' then
          if i + 1 < line.length && line(i + 1) == '"' then { sb.append('"'); i += 1 }
          else quoted = false
        else sb.append(c)
      else if c == '"' then quoted = true
      else if c == ',' then { out += sb.toString; sb.clear() }
      else sb.append(c)
      i += 1
    out += sb.toString
    out.result()

  /** `lines` are data rows (no header) whose last field is the procedure id: already set on
    * eForms rows, empty on legacy rows. Returns the same rows, in order, with it filled.
    */
  def link(lines: Seq[String]): Seq[String] =
    val parsed = lines.map(fields)
    val parent = scala.collection.mutable.Map.empty[String, String]
    def find(x: String): String =
      var root = x
      while parent.getOrElseUpdate(root, root) != root do root = parent(root)
      parent(x) = root
      root
    def union(a: String, b: String): Unit = parent(find(a)) = find(b)

    def noticeId(f: Vector[String]): String =
      val raw = f.lift(NoticeIdCol).getOrElse("")
      normalise(raw).getOrElse(raw.trim)
    def refs(f: Vector[String]): List[String] =
      f.lift(RefNoticeCol).getOrElse("").split(';').toList.flatMap(normalise)

    parsed.foreach { f =>
      val id = noticeId(f)
      find(id)
      refs(f).foreach(union(id, _))
    }
    // Earliest eForms procedure id per group: (publication date, uuid), smallest first.
    val official = parsed
      .filter(_.last.nonEmpty)
      .groupMapReduce(f => find(noticeId(f)))(f => (f.lift(PublicationDateCol).getOrElse(""), f.last))(
        (a, b) => if Ordering[(String, String)].lteq(a, b) then a else b
      )
    val earliest = parent.keys.toList.groupMapReduce(find)(identity)((a, b) =>
      if Ordering[(Int, Long, String)].lteq(sortKey(a), sortKey(b)) then a else b
    )
    lines.zip(parsed).map { (line, f) =>
      if f.last.nonEmpty then line
      else
        val group = find(noticeId(f))
        line + official.get(group).map(_._2).getOrElse(earliest(group))
    }

  def pipe[F[_]]: fs2.Pipe[F, String, String] =
    _.fold(Vector.empty[String])(_ :+ _).flatMap(all => Stream.emits(link(all)))
