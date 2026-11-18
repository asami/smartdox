package org.smartdox.references

import java.util.Locale
import org.goldenport.collection.VectorMap
import org.goldenport.i18n.I18NContext
import org.goldenport.tree.TreeTransformer
import org.smartdox.transformers.LanguageFilterTransformer
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox._

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */
class NumberedReferenceIndexSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "the per-document reference index" should {
    "resolve forward and repeated references while counting unlabeled targets separately" in {
      Given("a document with independent figure and table targets")
      val figure = Figure(ReferenceImg("one.png"), Figcaption("First"))
      val target = Figure(ReferenceImg("two.png"), Figcaption("Second"), Some("fig-second"))
      val table = Table.empty.copy(caption = Some(Caption("A table")), label = Some("tab-first"))
      val document = Document(Head(), Body(List(
        Paragraph(List(NumberedReference("#fig-second"), NumberedReference("#tab-first"), NumberedReference("#fig-second"))),
        figure, table, target
      )))

      When("the complete effective document is indexed")
      val result = NumberedReferenceIndex.build(document)

      Then("references use the existing target numbers without changing counters")
      result.isRight shouldBe true
      val index = result.toOption.get
      index.target("fig-second").map(_.number) shouldBe Some("2")
      index.target("tab-first").map(_.number) shouldBe Some("1")
      index.references.map(_.target.number) shouldBe Vector("2", "1", "2")
    }

    "exclude an empty figure caption from numbering and reject its reference" in {
      Given("a labeled figure with an empty caption followed by a captioned figure")
      val empty = Figure(ReferenceImg("empty.png"), Figcaption(Nil), Some("empty"))
      val visible = Figure(ReferenceImg("visible.png"), Figcaption("Visible"), Some("visible"))
      val document = Document(Head(), Body(List(empty, visible)))

      When("the document is indexed and the empty figure is referenced")
      val index = NumberedReferenceIndex.build(document).toOption.get
      val referenced = Document(Head(), Body(List(Paragraph(List(NumberedReference("#empty"))), empty, visible)))
      val failure = NumberedReferenceIndex.build(referenced)

      Then("the captioned figure is first and the empty figure is an unnumbered target")
      index.target("visible").map(_.number) shouldBe Some("1")
      index.target("empty") shouldBe None
      failure.isLeft shouldBe true
      failure.swap.toOption.get.map(_.code) should contain ("document.reference.unnumbered-target")
    }

    "exclude hidden content and isolate numbering between documents" in {
      Given("one document with hidden and visible figures and a second independent document")
      val hidden = Figure(ReferenceImg("hidden.png"), Figcaption("Hidden"), Some("hidden"), VectorMap("hidden" -> "hidden"))
      val visible = Figure(ReferenceImg("visible.png"), Figcaption("Visible"), Some("visible"))
      val first = Document(Head(), Body(List(hidden, visible)))
      val second = Document(Head(), Body(List(visible)))

      When("each document is indexed")
      val firstindex = NumberedReferenceIndex.build(first).toOption.get
      val secondindex = NumberedReferenceIndex.build(second).toOption.get

      Then("hidden targets do not consume a number and neither document shares counters")
      firstindex.target("hidden") shouldBe None
      firstindex.target("visible").map(_.number) shouldBe Some("1")
      secondindex.target("visible").map(_.number) shouldBe Some("1")
    }

    "report missing and duplicate labels as terminal source diagnostics" in {
      Given("a missing reference and two definitions of the same figure label")
      val figure = Figure(ReferenceImg("one.png"), Figcaption("First"), Some("fig"))
      val other = Figure(ReferenceImg("two.png"), Figcaption("Second"), Some("fig"))
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#missing"))), figure, other)))

      When("the document index is built")
      val result = NumberedReferenceIndex.build(document)

      Then("both deterministic errors are terminal and non-retryable")
      result.isLeft shouldBe true
      val errors = result.swap.toOption.get
      errors.map(_.code) should contain allOf ("document.reference.duplicate-label", "document.reference.undefined")
      errors.foreach { error =>
        error.terminal shouldBe true
        error.retryable shouldBe false
      }
    }

    "locate invalid and undefined references in their source" in {
      Given("malformed and undefined references with source locations")
      val location = org.goldenport.parser.ParseLocation(Some(new java.net.URI("source.dox")), Some(7), Some(5))
      val document = Document(Head(), Body(List(Paragraph(List(
        NumberedReference("#", location = Some(location)),
        NumberedReference("#missing", location = Some(location))
      )))))

      When("the effective document is resolved")
      val result = NumberedReferenceIndex.build(document)

      Then("both errors retain the authored source position")
      result.isLeft shouldBe true
      val errors = result.swap.toOption.get
      errors.map(_.code) should contain allOf ("document.reference.invalid-label", "document.reference.undefined")
      errors.foreach { error =>
        error.sourceIdentity shouldBe Some("source.dox")
        error.line shouldBe Some(7)
        error.column shouldBe Some(5)
      }
    }

    "distinguish an uncaptioned target from an ordinary section" in {
      Given("a labeled uncaptioned table and labeled ordinary section")
      val table = Table.empty.copy(label = Some("table"))
      val section = Section(List(Text("Main")), Nil, attributes = VectorMap("id" -> "main"))
      val document = Document(Head(), Body(List(Paragraph(List(
        NumberedReference("#table"), NumberedReference("#main")
      )), table, section)))

      When("the references are resolved")
      val result = NumberedReferenceIndex.build(document)

      Then("the diagnostics identify their different non-numbered target kinds")
      result.isLeft shouldBe true
      result.swap.toOption.get.map(_.code) should contain allOf (
        "document.reference.unnumbered-target", "document.reference.invalid-target"
      )
    }

    "resolve only references in the selected localized spans" in {
      Given("Japanese and English spans with different reference targets")
      val japanese = Span.create(Locale.JAPANESE, List(NumberedReference("#fig")))
      val english = Span.create(Locale.ENGLISH, List(NumberedReference("#missing")))
      val target = Figure(ReferenceImg("one.png"), Figcaption("図"), Some("fig"))
      val document = Document(Head(), Body(List(Paragraph(List(japanese, english)), target)))
      val context = TreeTransformer.Context.default[Dox].withI18NContext(I18NContext.default.withLocale(Locale.JAPANESE))

      When("the Japanese document is selected and indexed")
      val selected = Dox.transformDocument(document, LanguageFilterTransformer._strict(context))
      val result = NumberedReferenceIndex.build(selected)

      Then("the excluded English reference cannot produce an error")
      result.isRight shouldBe true
      result.toOption.get.references.map(_.target.label) shouldBe Vector(Some("fig"))
    }

    "retain the appendix boundary after locale selection" in {
      Given("a main section and a labeled appendix in different locales")
      val main = Section(List(Text("Main")), Nil, attributes = VectorMap("lang" -> "en"))
      val appendix = Section(List(Text("付録")), Nil, attributes = VectorMap("lang" -> "ja"))
      val document = Document(Head(), Body(List(main, AppendixMarker(""), SectionLabelMarker("app"), appendix)))
      val context = TreeTransformer.Context.default[Dox].withI18NContext(I18NContext.default.withLocale(Locale.JAPANESE))

      When("Japanese content is selected before indexing")
      val selected = Dox.transformDocument(document, LanguageFilterTransformer._strict(context))
      val result = NumberedReferenceIndex.build(selected)

      Then("the surviving appendix still starts at A")
      result.isRight shouldBe true
      result.toOption.get.target("app").map(_.number) shouldBe Some("A")
    }

    "number appendix headings beyond Z and continue figure and table counters" in {
      Given("captioned targets before and after the appendix boundary and 53 appendix sections")
      val firstfigure = Figure(ReferenceImg("one.png"), Figcaption("One"), Some("one"))
      val secondfigure = Figure(ReferenceImg("two.png"), Figcaption("Two"), Some("two"))
      val firsttable = Table.empty.copy(caption = Some(Caption("One table")), label = Some("table-one"))
      val secondtable = Table.empty.copy(caption = Some(Caption("Two tables")), label = Some("table-two"))
      val sections = (1 to 53).toList.map { ordinal =>
        val contents = if (ordinal == 27) List(secondfigure, secondtable, Section(List(Text("Detail")), Nil)) else Nil
        Section(List(Text("Appendix")), contents)
      }
      val document = Document(Head(), Body(List(firstfigure, firsttable, AppendixMarker("")) ++ sections))

      When("the document is indexed")
      val result = NumberedReferenceIndex.build(document)

      Then("appendices use bijective numbering and figure/table counters do not reset")
      result.isRight shouldBe true
      val index = result.toOption.get
      val appendices = index.targets.filter(_.kind == NumberedTargetKind.Appendix).map(_.number)
      Vector(appendices(0), appendices(25), appendices(26), appendices(27), appendices(51), appendices(52)) shouldBe
        Vector("A", "Z", "AA", "AB", "AZ", "BA")
      index.targets.filter(_.kind == NumberedTargetKind.AppendixSection).map(_.number) shouldBe Vector("AA.1")
      index.target("two").map(_.number) shouldBe Some("2")
      index.target("table-two").map(_.number) shouldBe Some("2")
    }

    "diagnose an appendix marker without a following top-level heading" in {
      Given("an appendix marker at a known source location without a heading")
      val location = org.goldenport.parser.ParseLocation(Some(new java.net.URI("source.dox")), Some(3), Some(1))
      val document = Document(Head(), Body(List(AppendixMarker("", Some(location)))))

      When("the document is indexed")
      val result = NumberedReferenceIndex.build(document)

      Then("the syntax diagnostic identifies the marker's source")
      result.isLeft shouldBe true
      val error = result.swap.toOption.get.head
      error.code shouldBe "document.syntax.invalid"
      error.sourceIdentity shouldBe Some("source.dox")
      error.line shouldBe Some(3)
    }

    "continue appendix numbering after a marker at the end of the preceding section" in {
      Given("a main section whose logical contents end with an appendix marker and label")
      val main = Section(List(Text("Main")), List(AppendixMarker(""), SectionLabelMarker("app")))
      val appendix = Section(List(Text("Method")), List(Section(List(Text("Detail")), Nil)))
      val document = Document(Head(), Body(List(main, appendix)))

      When("the effective document is indexed")
      val result = NumberedReferenceIndex.build(document)

      Then("the next top-level section and its child use appendix numbers")
      result.isRight shouldBe true
      val index = result.toOption.get
      index.target("app").map(_.number) shouldBe Some("A")
      index.targets.filter(_.kind == NumberedTargetKind.AppendixSection).map(_.number) shouldBe Vector("A.1")
    }
  }
}
