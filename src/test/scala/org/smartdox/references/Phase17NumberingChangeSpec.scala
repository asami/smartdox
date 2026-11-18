package org.smartdox.references

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox._
import org.smartdox.converters.Dox2LatexConverter

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */
class Phase17NumberingChangeSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "document numbering after target changes" should {
    "follow target order while repeated references retain their identity" in {
      Given("a target, an unreferenced figure and a second target in different orders")
      val target = Figure(ReferenceImg("target.png"), Figcaption("Target"), Some("target"))
      val extra = Figure(ReferenceImg("extra.png"), Figcaption("Unreferenced"))
      val other = Figure(ReferenceImg("other.png"), Figcaption("Other"), Some("other"))
      val variants = Vector(
        (List(extra, target, other), "2"),
        (List(target, other), "1"),
        (List(other, extra, target), "3"),
        (List(target, extra, other), "1")
      )

      When("each document resolves two forward references to the same label")
      variants.foreach { case (figures, expected) =>
        val references = Paragraph(List(NumberedReference("#target"), NumberedReference("#target")))
        val document = Document(Head(), Body(references :: figures))
        val result = NumberedReferenceIndex.build(document)

        Then("both references point to that target and its position determines its number")
        result.isRight shouldBe true
        val index = result.toOption.get
        index.target("target").map(_.number) shouldBe Some(expected)
        index.references.map(_.target.label) shouldBe Vector(Some("target"), Some("target"))
        index.references.map(_.target.number) shouldBe Vector(expected, expected)
      }
    }

    "select the native PDF link driver for each LaTeX engine" in {
      Given("an appendix document rendered with each supported engine")
      val document = Document(Head(), Body(List(AppendixMarker(""), Section(List(Text("First")), Nil))))

      When("the converter generates each preamble")
      val lua = new Dox2LatexConverter(engine = Dox2LatexConverter.Engine.LuaLatex).convert(document).take
      val up = new Dox2LatexConverter(engine = Dox2LatexConverter.Engine.UpLatex).convert(document).take
      val default = new Dox2LatexConverter().convert(document).take

      Then("UpLaTeX selects dvipdfmx while LuaLaTeX and the default use the native driver")
      up should include ("\\usepackage[dvipdfmx]{hyperref}")
      up should not include ("\\usepackage{hyperref}")
      lua should include ("\\usepackage{hyperref}")
      lua should not include ("\\usepackage[dvipdfmx]{hyperref}")
      default should include ("\\usepackage{hyperref}")
      default should not include ("\\usepackage[dvipdfmx]{hyperref}")
    }

    "emit expandable appendix heading formats for both locales" in {
      Given("an appendix with a numbered descendant")
      val descendant = Section(List(Text("Detail")), Nil)
      val section = Section(List(Text("First")), List(descendant))
      val document = Document(Head(), Body(List(AppendixMarker(""), section)))

      When("the document is converted in Japanese and English")
      val outputs = Vector("ja", "en").map { locale =>
        val converter = new Dox2LatexConverter()
        converter.setOutputLocale(Some(locale))
        locale -> converter.convert(document).take
      }

      Then("section formatting uses an expandable selector and localizes only appendix headings")
      outputs.foreach { case (locale, latex) =>
        val prefix = if (locale == "ja") "付録" else "Appendix "
        latex should include (s"\\def\\doxappendixsection#1{$prefix#1:}")
        latex should include ("\\expandafter\\let\\csname doxformat@section\\endcsname\\doxappendixsection")
        latex should include ("\\def\\@seccntformat#1{\\ifcsname doxformat@#1\\endcsname")
        latex should include ("\\else\\csname the#1\\endcsname\\fi\\quad}")
        latex should not include ("\\doxcurrent")
        latex should include ("\\section{First}")
        latex should include ("\\subsection{Detail}")
      }
    }

    "allow page breaks after empty appendix headings and keep contents labels separated" in {
      Given("an ordinary empty section, an empty labeled appendix and an appendix with body")
      val ordinary = Section(List(Text("Ordinary")), Nil)
      val empty = Section(List(Text("Empty")), Nil)
      val nonempty = Section(List(Text("Body")), List(Paragraph(List(Text("Content")))))
      val document = Document(Head(), Body(List(ordinary, AppendixMarker(""), SectionLabelMarker("empty"), empty, nonempty)))

      When("the document is converted for each locale")
      Vector("ja", "en").foreach { locale =>
        val converter = new Dox2LatexConverter()
        converter.setOutputLocale(Some(locale))
        val latex = converter.convert(document).take

        Then("the appendix contents label has natural width and only the empty appendix has a break opportunity")
        val prefix = if (locale == "ja") "付録" else "Appendix "
        latex should include (s"\\def\\numberline####1{\\hbox{$prefix####1:}\\quad}")
        latex should include ("\\section{Empty}\n\\label{doxref-656d707479}\n\\leavevmode\\par\\penalty0")
        latex should not include ("\\section{Ordinary}\n\\leavevmode\\par\\penalty0")
        latex should not include ("\\section{Body}\n\\leavevmode\\par\\penalty0")
      }
    }

    "renumber labeled appendices after insertion, deletion and reordering" in {
      Given("two labeled appendices with one labeled descendant")
      val first = Section(List(Text("First")), List(SectionLabelMarker("detail"), Section(List(Text("Detail")), Nil)))
      val second = Section(List(Text("Second")), Nil)
      val extra = Section(List(Text("Extra")), Nil)
      val variants = Vector(
        (List(SectionLabelMarker("first"), first, SectionLabelMarker("second"), second), "A", "B"),
        (List(extra, SectionLabelMarker("first"), first, SectionLabelMarker("second"), second), "B", "C"),
        (List(SectionLabelMarker("second"), second, SectionLabelMarker("first"), first), "B", "A")
      )

      When("each appendix sequence is indexed")
      variants.foreach { case (sections, firstnumber, secondnumber) =>
        val document = Document(Head(), Body(AppendixMarker("") :: sections))
        val result = NumberedReferenceIndex.build(document)

        Then("labels retain their target identity and descendant numbering follows its parent")
        result.isRight shouldBe true
        val index = result.toOption.get
        index.target("first").map(_.number) shouldBe Some(firstnumber)
        index.target("second").map(_.number) shouldBe Some(secondnumber)
        index.target("detail").map(_.number) shouldBe Some(firstnumber + ".1")
      }
    }
  }
}
