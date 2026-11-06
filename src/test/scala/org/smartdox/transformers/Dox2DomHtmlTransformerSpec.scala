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
