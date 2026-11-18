package org.smartdox.transformers

import java.util.Locale
import org.scalacheck.Gen
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import org.goldenport.collection.VectorMap
import org.smartdox._
import org.smartdox.generator.Context
import org.smartdox.diagnostics.StructuredRenderingDiagnosticException
import org.w3c.dom.Element

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */
class NumberedHtmlProjectionSpec extends AnyWordSpec with Matchers with GivenWhenThen with ScalaCheckPropertyChecks {
  private def _elements(dom: org.w3c.dom.Document, tag: String): Vector[Element] = {
    val nodes = dom.getElementsByTagName(tag)
    (0 until nodes.getLength).map(x => nodes.item(x).asInstanceOf[Element]).toVector
  }

  private def _render(document: Document, locale: Locale): org.w3c.dom.Document = {
    val context = Context.create().withTargetI18NContext(locale)
    new Dox2DomHtmlTransformer(context, Dox2DomHtmlTransformer.Rule.empty).documentOut(document)
  }

  "HTML numbered references" should {
    "render standalone HTML and report unresolved references with structured diagnostics" in {
      Given("a standalone document and a fragment without document context")
      val figure = Figure(ReferenceImg("one.png"), Figcaption("Example"), Some("fig"))
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#fig"))), figure)))
      val context = Context.create().withTargetI18NContext(Locale.ENGLISH)
      val transformer = new Dox2DomHtmlTransformer(context, Dox2DomHtmlTransformer.Rule.empty)
      val fragment = Div(List(Paragraph(List(NumberedReference("#fig")))))
      When("the public HTML transformer renders the document and a separate transformer renders the fragment")
      val html = Dox2HtmlTransformer(context, Dox2HtmlTransformer.Rule.default).transform(document).toOption.get
      val error = intercept[StructuredRenderingDiagnosticException] {
        transformer.divOut(fragment)
      }
      Then("the caption and reference are emitted and the fragment reports its missing document context")
      html should include ("Figure 1: Example")
      html should include ("Figure 1</a>")
      error.diagnostic.code shouldBe "document.reference.undefined"
    }

    "connect localized captions and forward references to a distinct existing anchor" in {
      val labels = Gen.oneOf("図-a", "fig&x", "é", "e\u0301", "dox-ref-1")
      forAll(labels) { label =>
        Given("a captioned figure with a generated Unicode or reserved-prefix label")
        val figure = Figure(ReferenceImg("one.png"), Figcaption("Example"), Some(label))
        val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#" + label))), figure)))
        When("the document is rendered in Japanese and English")
        val rendered = List(Locale.JAPANESE -> "図1", Locale.ENGLISH -> "Figure 1").map { case (locale, expected) =>
          (_render(document, locale), expected)
        }
        Then("reference text and caption agree and the href names an emitted anchor")
        rendered.foreach { case (dom, expected) =>
          val anchors = _elements(dom, "a")
          val link = anchors.find(_.getAttribute("href").startsWith("#")).get
          link.getTextContent shouldBe expected
          _elements(dom, "FIGCAPTION").head.getTextContent shouldBe (expected + ": Example")
          anchors.map(_.getAttribute("id")) should contain (link.getAttribute("href").drop(1))
          link.getAttribute("href").drop(1) should not be (label)
        }
      }
    }

    "preserve excluded content without resolving its nested references" in {
      Given("hidden and decorative subtrees with references and a visible numbered figure")
      val figure = Figure(ReferenceImg("one.png"), Figcaption("Visible"), Some("fig"))
      val hidden = Div(List(Div(List(Paragraph(List(Text("Hidden prose"), NumberedReference("#fig")))))),
        VectorMap("aria-hidden" -> "true"))
      val decorative = Div(List(Paragraph(List(Text("Decorative prose"), NumberedReference("#missing")))),
        VectorMap("role" -> "presentation"))
      val document = Document(Head(), Body(List(hidden, decorative, Paragraph(List(NumberedReference("#fig"))), figure)))
      When("the document is rendered")
      val dom = _render(document, Locale.ENGLISH)
      Then("ordinary excluded content and attributes remain, while only the visible reference is numbered")
      val divs = _elements(dom, "div")
      divs.exists(x => x.getAttribute("aria-hidden") == "true" && x.getTextContent.contains("Hidden prose")) shouldBe true
      divs.exists(x => x.getAttribute("role") == "presentation" && x.getTextContent.contains("Decorative prose")) shouldBe true
      _elements(dom, "a").count(_.getTextContent == "Figure 1") shouldBe 1
      _elements(dom, "FIGCAPTION").head.getTextContent shouldBe "Figure 1: Visible"
    }

    "preserve excluded body content without resolving its references" in {
      Given("a body excluded by each supported attribute, with prose and an undefined reference")
      val exclusions = Vector(
        VectorMap("hidden" -> "hidden", "id" -> "body-id"),
        VectorMap("aria-hidden" -> "true", "id" -> "body-id"),
        VectorMap("role" -> "presentation", "id" -> "body-id"),
        VectorMap("role" -> "none", "id" -> "body-id")
      )
      When("each document is rendered")
      val rendered = exclusions.map { attributes =>
        val body = Body(List(Paragraph(List(Text("Body prose"), NumberedReference("#missing")))), attributes)
        (attributes, _render(Document(Head(), body), Locale.ENGLISH))
      }
      Then("body attributes and prose remain without a resolved link")
      rendered.foreach { case (attributes, dom) =>
        val body = _elements(dom, "body").head
        attributes.toVector.foreach { case (name, value) => body.getAttribute(name) shouldBe value }
        body.getTextContent should include ("Body prose")
        _elements(dom, "a").exists(_.getAttribute("href") == "#missing") shouldBe false
      }
    }

    "exclude references within hidden inline wrappers in captions" in {
      Given("a caption with a hidden inline span containing an undefined reference")
      val span = Span(List(Text("Hidden caption prose"), NumberedReference("#missing")),
        VectorMap("aria-hidden" -> "true"))
      val figure = Figure(ReferenceImg("one.png"), Figcaption(List(Text("Visible "), span)), Some("fig"))
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#fig"))), figure)))
      When("the document is rendered")
      val dom = _render(document, Locale.ENGLISH)
      Then("the span and its prose remain and the visible reference resolves")
      val spans = _elements(dom, "span")
      spans.exists(x => x.getAttribute("aria-hidden") == "true" && x.getTextContent == "Hidden caption prose") shouldBe true
      _elements(dom, "a").count(_.getTextContent == "Figure 1") shouldBe 1
    }

    "preserve directly rendered hidden block roots and restore reference handling" in {
      Given("a transformer and hidden div and paragraph roots with unresolved references")
      val transformer = new Dox2DomHtmlTransformer(Context.create().withTargetI18NContext(Locale.ENGLISH), Dox2DomHtmlTransformer.Rule.empty)
      val div = Div(List(Paragraph(List(Text("Div prose"), NumberedReference("#missing")))), VectorMap("hidden" -> "hidden"))
      val paragraph = Paragraph(List(Text("Paragraph prose"), NumberedReference("#missing")), VectorMap("role" -> "none"))
      When("the roots are rendered directly")
      val rendereddiv = transformer.divOut(div)
      val renderedparagraph = transformer.paragraphOut(paragraph)
      Then("their ordinary content and attributes are retained")
      rendereddiv.getTextContent shouldBe "Div prose"
      rendereddiv.asInstanceOf[Element].getAttribute("hidden") shouldBe "hidden"
      renderedparagraph.getTextContent shouldBe "Paragraph prose"
      renderedparagraph.asInstanceOf[Element].getAttribute("role") shouldBe "none"
      When("a visible fragment is rendered afterward")
      val error = intercept[StructuredRenderingDiagnosticException] {
        transformer.divOut(Div(List(Paragraph(List(NumberedReference("#missing"))))))
      }
      Then("the missing document context still produces a structured diagnostic")
      error.diagnostic.code shouldBe "document.reference.undefined"
    }

    "report a visible undefined reference" in {
      Given("a document with a visible reference to a missing target")
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#missing"))))))
      When("the document is rendered")
      val error = intercept[StructuredRenderingDiagnosticException] { _render(document, Locale.ENGLISH) }
      Then("the structured undefined-reference diagnostic remains terminal")
      error.diagnostic.code shouldBe "document.reference.undefined"
    }

    "reserve IDs emitted inside excluded content" in {
      Given("a hidden legacy ID matching the first generated figure anchor")
      val hidden = Div(List(Paragraph(List(Text("Preserved")))), VectorMap("hidden" -> "hidden", "id" -> "dox-ref-u1"))
      val figure = Figure(ReferenceImg("one.png"), Figcaption("Visible"), None)
      val document = Document(Head(), Body(List(hidden, figure)))
      When("the document is rendered")
      val dom = _render(document, Locale.ENGLISH)
      Then("the legacy ID remains and every emitted ID is unique")
      val nodes = dom.getElementsByTagName("*")
      val ids = (0 until nodes.getLength).map(x => nodes.item(x).asInstanceOf[Element].getAttribute("id")).filter(_.nonEmpty)
      ids should contain ("dox-ref-u1")
      ids.distinct shouldBe ids
      _elements(dom, "FIGCAPTION").head.getTextContent shouldBe "Figure 1: Visible"
    }

    "number tables independently and retain target identity across reordering" in {
      Given("a captioned table, a figure and a table reference")
      val table = org.smartdox.Table.empty.copy(caption = Some(Caption("Data")), label = Some("tab-data"))
      val figure = Figure(ReferenceImg("one.png"), Figcaption("Picture"), Some("fig-picture"))
      val paragraph = Paragraph(List(NumberedReference("#tab-data")))
      When("the figure is inserted before the table")
      val first = _render(Document(Head(), Body(List(paragraph, table))), Locale.ENGLISH)
      val second = _render(Document(Head(), Body(List(paragraph, figure, table))), Locale.ENGLISH)
      Then("the table remains Table 1 and its fragment identity is unchanged")
      val firstlink = _elements(first, "a").find(_.getTextContent == "Table 1").get
      val secondlink = _elements(second, "a").find(_.getTextContent == "Table 1").get
      firstlink.getAttribute("href") shouldBe secondlink.getAttribute("href")
      _elements(second, "CAPTION").head.getTextContent shouldBe "Table 1: Data"
      _elements(second, "FIGCAPTION").head.getTextContent shouldBe "Figure 1: Picture"
    }

    "keep ordinary section anchors while adding collision-free contents targets" in {
      Given("a legacy section ID that resembles the generated ID prefix")
      val legacy = Section(List(Text("Main")), Nil, attributes = VectorMap("id" -> "dox-ref-1"))
      val appendix = Section(List(Text("Method")), Nil, attributes = VectorMap("id" -> "old-appendix"))
      val document = Document(Head(), Body(List(legacy, AppendixMarker(""), appendix)))
      When("the document is rendered with appendix contents")
      val dom = _render(document, Locale.ENGLISH)
      Then("both legacy IDs remain and generated contents links target distinct anchors")
      val sections = _elements(dom, "section")
      sections.map(_.getAttribute("id")) should contain allOf ("dox-ref-1", "old-appendix")
      val anchors = _elements(dom, "a")
      val ids = anchors.map(_.getAttribute("id")).filter(_.nonEmpty)
      ids.distinct shouldBe ids
      ids should not contain ("dox-ref-1")
      val nav = _elements(dom, "nav").head
      nav.getTextContent should include ("Main")
      nav.getTextContent should include ("Appendix A: Method")
      val links = nav.getElementsByTagName("a")
      (0 until links.getLength).foreach { index =>
        ids should contain (links.item(index).asInstanceOf[Element].getAttribute("href").drop(1))
      }
    }

    "render localized appendix contents and descendants beyond Z" in {
      Given("53 appendix sections and a labeled subsection of appendix AA")
      val sections = (1 to 53).toList.map { number =>
        if (number == 27) Section(List(Text("Method")), List(
          SectionLabelMarker("detail"), Section(List(Text("Detail")), Nil)))
        else Section(List(Text("Part " + number)), Nil)
      }
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#detail"))), AppendixMarker("")) ++ sections))
      When("the same document is rendered in alternating locales")
      val english = _render(document, Locale.ENGLISH)
      val japanese = _render(document, Locale.JAPANESE)
      val again = _render(document, Locale.ENGLISH)
      Then("headings, references, and contents use the same bijective and descendant numbers")
      val text = _elements(english, "nav").head.getTextContent
      text should include ("Appendix Z: Part 26")
      text should include ("Appendix AA: Method")
      text should include ("A" + "A.1 Detail")
      text should include ("Appendix BA: Part 53")
      _elements(japanese, "nav").head.getTextContent should include ("付録AA: Method")
      _elements(again, "nav").head.getTextContent shouldBe text
      _elements(english, "a").exists(x => x.getTextContent == "AA.1" && x.getAttribute("href").startsWith("#")) shouldBe true
    }

    "renumber independently when targets are inserted, deleted or reordered" in {
      Given("two labeled figures and a repeated reference")
      val first = Figure(ReferenceImg("one.png"), Figcaption("First"), Some("first"))
      val second = Figure(ReferenceImg("two.png"), Figcaption("Second"), Some("second"))
      def _document_(figures: List[Dox]): Document = Document(Head(), Body(
        List(Paragraph(List(NumberedReference("#second"), NumberedReference("#second")))) ++ figures))
      When("documents are independently rendered in different orders")
      val original = _render(_document_(List(first, second)), Locale.ENGLISH)
      val reordered = _render(_document_(List(second, first)), Locale.ENGLISH)
      val deleted = _render(_document_(List(second)), Locale.ENGLISH)
      Then("references follow target order without consuming a number")
      _elements(original, "a").count(_.getTextContent == "Figure 2") shouldBe 2
      _elements(reordered, "a").count(_.getTextContent == "Figure 1") shouldBe 2
      _elements(deleted, "a").count(_.getTextContent == "Figure 1") shouldBe 2
      _elements(original, "FIGCAPTION").last.getTextContent shouldBe "Figure 2: Second"
    }
  }
}
