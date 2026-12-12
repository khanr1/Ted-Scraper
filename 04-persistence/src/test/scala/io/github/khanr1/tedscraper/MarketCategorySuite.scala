package io.github.khanr1.tedscraper

import weaver.*

import io.github.khanr1.tedscraper.services.MarketCategory

/** The `category` column: a keyword label on the row's own text (pure, no fixtures). */
object MarketCategorySuite extends FunSuite:

  // A 35-field data row with only the columns the tagger reads.
  private def row(
    id: String,
    title: String = "",
    lot: String = "",
    cpv: String = "38000000",
    winner: String = "",
    buyer: String = "",
    description: String = ""
  ): String =
    val f = Array.fill(35)("")
    f(1) = id; f(5) = buyer; f(10) = title; f(11) = description; f(12) = cpv
    f(21) = lot; f(29) = winner
    f.mkString(",")

  private def categories(rows: String*): List[String] =
    MarketCategory.tag(rows).map(_.split(",", -1).last).toList

  test("the category is appended as one more field and nothing else changes") {
    val r = row("1-2024", title = "Dilution refrigerator")
    val out = MarketCategory.tag(List(r))
    expect(out == List(r + ",dilution")) and expect(out.head.split(",", -1).length == 36)
  }

  test("dilution refrigerators are recognised in the languages of the notices") {
    val titles = List(
      "Cryogen-free dilution refrigerator",
      "He3/He4 Verdünnungskryostat",
      "Trocken-Misch-Kryostat",
      "Criostato a diluizione",
      "Refrigerador de dilución 3He-4He",
      "Réfrigérateur à dilution",
      "Criòstat de dilució per a mesures de transport",
      "100mKelvin Refrigerator",
      "SubKelvin fridge"
    )
    val out = titles.zipWithIndex.flatMap((t, i) => categories(row(s"$i-2024", title = t)))
    expect(out.forall(_ == "dilution"))
  }

  test("dilution in the reagent sense is not a dilution refrigerator") {
    expect(categories(row("1-2024", title = "Tampon de dilution pour anticorps", cpv = "33696500")) ==
      List("other"))
  }

  test("a cryostat is research, medical or unclear depending on its context") {
    val out = categories(
      row("1-2024", title = "Closed-cycle optical cryostat with 9 T magnet"),
      row("2-2024", title = "Kriostat", buyer = "Szpital Uniwersytecki w Krakowie"),
      row("3-2024", title = "Kryostat mit Mikrotom"),
      row("4-2024", title = "Kryostat", cpv = "33100000"),
      row("5-2024", title = "Kriostats"),
      row("6-2024", title = "Criòstat per al servei d'anatomia patològica")
    )
    expect(out == List(
      "research_cryostat", "medical_cryostat", "medical_cryostat", "medical_cryostat", "cryostat_unclear",
      "medical_cryostat"
    ))
  }

  test("cryogenic systems described without the word cryostat") {
    val out = categories(
      row("1-2024", title = "Fornitura di un sistema criogenico a ciclo chiuso con magnete superconduttore"),
      row("2-2024", title = "PPMS DynaCool 9 Tesla", winner = "Quantum Design GmbH"),
      row("3-2024", title = "Tres sistemas de crioenfriamiento por tubo de pulsos"),
      row("4-2024", title = "Plataforma sub-K de Medidas Físicas Cryofree"),
      row("5-2024", title = "Cryogen-free 3T MRI scanner"),
      row("6-2024", title = "GC-MS system", description = "with a cryogen-free modulator"),
      row("7-2024", title = "12 T cryomagnetic system for nuclear magnetic resonance"),
      // A medical CPV code does not make a research maker's system a medical one.
      row("8-2024", title = "Système cryomagnétique 12 T", cpv = "33158100", winner = "ICEoxford Limited")
    )
    expect(out == List(
      "research_cryostat", "research_cryostat", "research_cryostat", "dilution", "medical_cryostat",
      "other", "research_cryostat", "research_cryostat"
    ))
  }

  test("histology cryostats named by their model, and a thermometer that only resolves millikelvins") {
    val out = categories(
      row("1-2024", title = "CM1860UV cryostat bundle"),
      row("2-2024", title = "Cryostat CryoStar NX50 with vacutome"),
      row("3-2024", title = "MKT 50 Millikelvin-Thermometer")
    )
    expect(out == List("medical_cryostat", "medical_cryostat", "other"))
  }

  test("a cryostat with nothing else said: research when a research-cryostat maker wins it") {
    val out = categories(
      row("1-2024", title = "Kryostat", winner = "Bluefors Oy"),
      row("2-2024", title = "Kryostat", winner = "Maybell Enterprises"),
      row("3-2024", title = "Kryostat")
    )
    expect(out == List("research_cryostat", "cryostat_unclear", "cryostat_unclear"))
  }

  test("with no cryostat named, the winner decides between the two vendor categories") {
    val out = categories(
      row("1-2024", title = "Measurement platform for the quantum lab", winner = "Bluefors Oy"),
      row("2-2024", title = "ICP plasma etcher", winner = "Oxford Instruments GmbH"),
      row("3-2024", title = "ICP plasma etcher", winner = "Some Company Ltd")
    )
    expect(out == List("cryo_vendor", "other_vendor_product", "other"))
  }

  test("one cryostat lot does not label the other lots of its notice") {
    val out = categories(
      row("1-2024", title = "Laboratory equipment", description = "incl. a cryostat", lot = "Sequencer"),
      row("1-2024", title = "Laboratory equipment", description = "incl. a cryostat",
        lot = "Helium flow cryostat"),
      row("1-2024", title = "Laboratory equipment", description = "incl. a cryostat", lot = "Furnace")
    )
    expect(out == List("other", "research_cryostat", "other"))
  }

  test("lots that say nothing take the notice title, but not when a lot names the cryostat") {
    val untitled = categories(
      row("1-2024", title = "Deux réfrigérateurs à dilution", lot = "Lot 1 - qubits supraconducteurs"),
      row("1-2024", title = "Deux réfrigérateurs à dilution", lot = "Lot 2 - qubits de spin")
    )
    val named = categories(
      row("2-2024", title = "Lasersystem und Kryostat", lot = "CW Lasersystem"),
      row("2-2024", title = "Lasersystem und Kryostat", lot = "Kryostat mit Helium")
    )
    expect(untitled == List("dilution", "dilution")) and
    expect(named == List("other", "research_cryostat"))
  }

  test("rows keep their order when the rows of a notice are not adjacent") {
    val out = categories(
      row("1-2024", title = "Dilution refrigerator"),
      row("2-2024", title = "Office chairs"),
      row("3-2024", title = "Mischkryostat")
    )
    expect(out == List("dilution", "other", "dilution"))
  }
