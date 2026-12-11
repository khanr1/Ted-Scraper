package io.github.khanr1.tedscraper

import weaver.*

import io.github.khanr1.tedscraper.services.ProcedureLinker

/** `procedure_id` resolution from TED's official links only (pure, no fixtures). */
object ProcedureLinkerSuite extends FunSuite:

  // A 35-field data row with only the columns the linker reads.
  private def row(id: String, date: String = "", ref: String = "", procedure: String = ""): String =
    val f = Array.fill(35)("")
    f(1) = id; f(3) = date; f(32) = ref; f(34) = procedure
    f.mkString(",")

  private def ids(rows: String*): List[String] =
    ProcedureLinker.link(rows).map(_.split(",", -1).last).toList

  test("publication numbers are normalised to number-year") {
    expect(ProcedureLinker.normalise("2015/S 239-433753").contains("433753-2015")) and
    expect(ProcedureLinker.normalise("2024/S 002-002339").contains("2339-2024")) and
    expect(ProcedureLinker.normalise("00616977-2024").contains("616977-2024")) and
    expect(ProcedureLinker.normalise("616977-2024").contains("616977-2024")) and
    expect(ProcedureLinker.normalise("not a number").isEmpty)
  }

  test("a legacy notice with no link is its own procedure") {
    expect(ids(row("2019/S 073-171997")) == List("171997-2019"))
  }

  test("a chain of references is one procedure, named after its earliest notice") {
    val out = ids(
      row("2023/S 217-680640", ref = "2023/S 134-428435"),
      row("2023/S 134-428435", ref = "2022/S 184-519493"),
      row("2022/S 184-519493"),
      row("2020/S 001-000001")
    )
    expect(out == List("519493-2022", "519493-2022", "519493-2022", "1-2020"))
  }

  test("the referenced notice names the procedure even when it is not in the CSV") {
    expect(ids(row("2016/S 046-075726", ref = "2015/S 239-433753;2015/S 85-151515")) ==
      List("151515-2015"))
  }

  test("eForms rows keep their procedure identifier; a referenced legacy notice takes it") {
    val out = ids(
      row("2023/S 208-656118"),
      row("11894-2025", "2025-01-10", ref = "656118-2023", procedure = "uuid-a"),
      row("28660-2025", "2025-01-20", procedure = "uuid-a"),
      row("99-2026", "2026-01-02", procedure = "uuid-b")
    )
    expect(out == List("uuid-a", "uuid-a", "uuid-a", "uuid-b"))
  }

  test("rows keep their order and content; quoted commas do not shift columns") {
    val quoted = row("2019/S 073-171997").replaceFirst(",,", ",\"a, b\",")
    val out = ProcedureLinker.link(List(quoted))
    expect(out.head == quoted + "171997-2019")
  }
