package org.smartdox.transformers

import java.util.Locale
import org.junit.runner.RunWith
import org.scalatestplus.junit.JUnitRunner
import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.GivenWhenThen
import org.smartdox._
import org.smartdox.generator.Context
import org.smartdox.parser.Dox2Parser

/*
 * @since   Apr.  6, 2026
 * @version Nov.  6, 2026
 * @author  ASAMI, Tomoharu
 */
@RunWith(classOf[JUnitRunner])
class Dox2DomHtmlTransformerSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "HTML caption numbering" should {
    "preserve authored figure and table contents and numbered links in both locales and modes" in {
      Given("localized authored captions, targets, references and a presented term")
      import org.smartdox.semanticweb.TermPresentation._
      val occurrence = Occurrence("caption-policy", "term-id", "concept-id", None,
        Label("用語", "ja"), Some(Label("Term", "en")), None, None, Role.Ordinary, Emphasis.Normal)
      val options = Options(Profile.Original, false, Vector(occurrence))
      val cases = List(
        (Locale.JAPANESE, "図の説明", "表の説明", "図1", "表1"),
        (Locale.ENGLISH, "Figure description", "Table description", "Figure 1", "Table 1")
      )
      When("the public HTML rule renders each document with default and authored-only captions")
      cases.foreach { case (locale, figuretext, tabletext, figurenumber, tablenumber) =>
        val figure = Figure(ReferenceImg("picture.png"), Figcaption(List(Text(figuretext), Bold(Text(" bold")))), Some("fig"))
        val table = Table(TBody(List(TR(List(TD("cell content")))))).copy(
          caption = Some(Caption(List(Text(tabletext), Bold(Text(" bold"))))), label = Some("tab"))
        val document = Document(Head(), Body(List(
          Paragraph(List(NumberedReference("#fig"), Text(" "), NumberedReference("#tab"), Text(" "), marker(occurrence))),
          figure, table)))
        val context = Context.create().withTargetI18NContext(locale)
        val default = Dox2HtmlTransformer.Rule.default.copy(termPresentation = Some(options))
        val authored = default.copy(captionNumbering = Dox2HtmlTransformer.CaptionNumbering.AuthoredOnly)
        val rendered = List(default, authored).map { rule =>
          val html = Dox2HtmlTransformer(context, rule).transform(document).toOption.get
          val dom = new Dox2DomHtmlTransformer(context, rule.toDox2DomHtmlTransformerRule).documentOut(document)
          (html, dom)
        }
        Then("captions differ only by their automatic prefixes and retain rich content")
        rendered.zipWithIndex.foreach { case ((html, dom), index) =>
          val figcaption = dom.getElementsByTagName("FIGCAPTION").item(0).asInstanceOf[org.w3c.dom.Element]
          val tabcaption = dom.getElementsByTagName("CAPTION").item(0).asInstanceOf[org.w3c.dom.Element]
          figcaption.getTextContent shouldBe ((if (index == 0) figurenumber + ": " else "") + figuretext + " bold")
          tabcaption.getTextContent shouldBe ((if (index == 0) tablenumber + ": " else "") + tabletext + " bold")
          figcaption.getElementsByTagName("b").getLength shouldBe 1
          tabcaption.getElementsByTagName("b").getLength shouldBe 1
          dom.getElementsByTagName("IMG").item(0).asInstanceOf[org.w3c.dom.Element].getAttribute("src") shouldBe "picture.png"
          dom.getElementsByTagName("TD").item(0).getTextContent shouldBe "cell content"
          val links = dom.getElementsByTagName("a")
          val anchors = (0 until links.getLength).map(i => links.item(i).asInstanceOf[org.w3c.dom.Element])
          List(figurenumber, tablenumber).foreach { number =>
            val link = anchors.find(_.getTextContent == number).get
            anchors.map(_.getAttribute("id")) should contain (link.getAttribute("href").stripPrefix("#"))
          }
          html should include (figuretext)
          html should include (tabletext)
          html should include ("picture.png")
          html should include ("cell content")
          html should include ("data-term-id=\"term-id\"")
        }
        val firstlinks = rendered.head._2.getElementsByTagName("a")
        val secondlinks = rendered.last._2.getElementsByTagName("a")
        (0 until firstlinks.getLength).map(i => firstlinks.item(i).asInstanceOf[org.w3c.dom.Element].getAttribute("href")) shouldBe
          (0 until secondlinks.getLength).map(i => secondlinks.item(i).asInstanceOf[org.w3c.dom.Element].getAttribute("href"))
      }
    }
  }

  "Term presentation" should {
    "restrict profile switching to rendered term elements while preserving code and roles" in {
      Given("a marker in code and ordinary and named sibling occurrences")
      import org.smartdox.semanticweb.TermPresentation._
      val code = Occurrence("code", "tc", "cc", None, Label("RetryCarrier", "en"), None, None, None, Role.Ordinary, Emphasis.Normal)
      val ordinary = Occurrence("ordinary", "to", "co", None, Label("普通", "ja"), Some(Label("ordinary", "en")), None, None, Role.Ordinary, Emphasis.Normal)
      val named = Occurrence("named", "tn", "cn", None, Label("名前", "ja"), Some(Label("named", "en")), None, None, Role.Named, Emphasis.Normal)
      val doc = Document(Head(), Body(List(Paragraph(List(Code(List(marker(code))), marker(ordinary), marker(named))))))
      val options = Options(Profile.Original, true, Vector(code, ordinary, named))
      When("the document is rendered with switching enabled")
      val dom = new Dox2DomHtmlTransformer(Context.create(), Dox2DomHtmlTransformer.Rule(termPresentation = Some(options))).documentOut(doc)
      Then("code remains outside the script selector and each sibling has a stable semantic class")
      val codes = dom.getElementsByTagName("code")
      codes.item(0).getTextContent shouldBe "RetryCarrier"
      val spans = dom.getElementsByTagName("span")
      val elements = (0 until spans.getLength).map(i => spans.item(i).asInstanceOf[org.w3c.dom.Element])
      elements.find(_.getAttribute("data-term-id") == "to").get.getAttribute("class") shouldBe "smartdox-term smartdox-term-ordinary"
      elements.find(_.getAttribute("data-term-id") == "tn").get.getAttribute("class") shouldBe "smartdox-term smartdox-term-named-pattern"
      val scripts = dom.getElementsByTagName("script")
      val switching = (0 until scripts.getLength).map(i => scripts.item(i).getTextContent)
        .filter(_.contains("data-smartdox-term-control"))
      switching.size shouldBe 1
      switching.head should include (".smartdox-term[data-label-original][data-label-established-japanese][data-label-japanese]")
    }

    "render a resolved label and accessible profile selector" in {
      Given("an explicitly marked occurrence and profile options")
      import org.smartdox.semanticweb.TermPresentation._
      val occurrence = Occurrence("o1", "t1", "c1", Some(new java.net.URI("https://example.org/t")),
        Label("再試行", "ja"), Some(Label("Retry & recover", "en")), None, None, Role.Named, Emphasis.Bold)
      val doc = Document(Head(), Body(List(Paragraph(List(Text("before "), marker(occurrence), Text(" after"))))))
      val options = Options(Profile.Original, true, Vector(occurrence))
      When("the document is rendered")
      val dom = new Dox2DomHtmlTransformer(Context.create(), Dox2DomHtmlTransformer.Rule(termPresentation = Some(options))).documentOut(doc)
      val links = dom.getElementsByTagName("a")
      Then("the identity, selected text, language and surrounding prose are preserved")
      links.getLength shouldBe 1
      val link = links.item(0).asInstanceOf[org.w3c.dom.Element]
      link.getAttribute("data-term-id") shouldBe "t1"
      link.getAttribute("lang") shouldBe "en"
      link.getTextContent shouldBe "Retry & recover"
      dom.getElementsByTagName("select").getLength shouldBe 1
      dom.getDocumentElement.getTextContent should include("before ")
      dom.getDocumentElement.getTextContent should include(" after")
    }
  }

  "Localized document titles" should {
    "use localized document title" in {
      Given("a document with English and Japanese titles")
      val context = Context.create().withTargetI18NContext(Locale.JAPANESE)
      val dox = Document(
        Head(metadata = org.smartdox.metadata.DocumentMetaData.empty.withTitle(List(
          Span.createEn("Literate Model Example: Address"),
          Span.createJa("文芸モデルの実例：住所")
        ))),
        Body(Nil)
      )
      When("the document is rendered in Japanese")
      val dom = new Dox2DomHtmlTransformer(context, Dox2DomHtmlTransformer.Rule.empty).documentOut(dox)
      val title = dom.getElementsByTagName("title").item(0).getTextContent
      Then("the Japanese title is rendered")
      title shouldBe "文芸モデルの実例：住所"
    }
  }

  "Localized section headings" should {
    "render parsed bilingual headings in each target locale and preserve ordinary content" in {
      Given("one parsed document with bilingual sections and ordinary content")
      val source = """# Introduction｜はじめに

Ordinary body.

## Details｜詳細

### Plain heading

More body.
"""
      val dox = Dox2Parser.parseWithFilename("headings.dox", source).asInstanceOf[Document]
      val locales = List(
        (Locale.JAPANESE, "はじめに", "詳細"),
        (Locale.ENGLISH, "Introduction", "Details")
      )

      When("the same document is rendered for Japanese and English")
      val rendered = locales.map { case (locale, heading, subheading) =>
        val context = Context.create().withTargetI18NContext(locale)
        val dom = new Dox2DomHtmlTransformer(context, Dox2DomHtmlTransformer.Rule.empty).documentOut(dox)
        (dom, heading, subheading)
      }

      Then("each locale has its own nonblank headings and retains ordinary content")
      rendered.foreach { case (dom, heading, subheading) =>
        dom.getElementsByTagName("h1").item(0).getTextContent shouldBe heading
        dom.getElementsByTagName("h2").item(0).getTextContent shouldBe subheading
        dom.getElementsByTagName("h3").item(0).getTextContent shouldBe "Plain heading"
        dom.getElementsByTagName("body").item(0).getTextContent should include ("Ordinary body.")
        dom.getElementsByTagName("body").item(0).getTextContent should include ("More body.")
        dom.getElementsByTagName("i18n").getLength shouldBe 0
      }
    }

    "preserve inline markup inside a localized fragment" in {
      Given("a heading containing a localized bold fragment")
      val fragment = I18NFragment.create(List[Dox](
        Span.create(Locale.ENGLISH, List(Bold(Text("Bold English")))),
        Span.create(Locale.JAPANESE, List(Bold(Text("太字の日本語"))))
      ))
      val dox = Document(Head(), Body(List(Section(List(fragment), Nil))))
      val context = Context.create().withTargetI18NContext(Locale.JAPANESE)

      When("the document is rendered in Japanese")
      val dom = new Dox2DomHtmlTransformer(context, Dox2DomHtmlTransformer.Rule.empty).documentOut(dox)

      Then("the localized text remains in a bold HTML element")
      val heading = dom.getElementsByTagName("h1").item(0).asInstanceOf[org.w3c.dom.Element]
      heading.getTextContent shouldBe "太字の日本語"
      heading.getElementsByTagName("b").getLength shouldBe 1
      heading.getElementsByTagName("b").item(0).getTextContent shouldBe "太字の日本語"
      dom.getElementsByTagName("i18n").getLength shouldBe 0
    }
  }
}
