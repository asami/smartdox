package org.smartdox.converters

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox._
import org.goldenport.collection.VectorMap

class Dox2LatexNumberedReferenceSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "LaTeX numbered references" should {
    "emit forward table references and the matching label after the caption" in {
      Given("a forward reference to a captioned table with a case-sensitive label")
      val table = Table(None, TBody(List(TR(List(TD("Value"))))), None, None, None,
        Some(Caption("Measurements")), Some("Tab-X"))
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#Tab-X"))), table)))
      val converter = new Dox2LatexConverter()
      converter.setOutputLocale(Some("en"))

      When("the document is converted")
      val latex = converter.convert(document).take

      Then("the reference and caption label use the same safe identifier")
      latex should include ("Figure")
      latex should include ("Table \\ref{doxref-5461622d58}")
      latex should include ("\\caption{Measurements}\\label{doxref-5461622d58}")
    }

    "localize captions independently of references for each engine and format" in {
      Given("a captioned table without a target label or reference")
      val table = Table(None, TBody(List(TR(List(TD("Value"))))), None, None, None,
        Some(Caption("Measurements")), None)
      val document = Document(Head(), Body(List(table)))
      val choices = for {
        engine <- List(Dox2LatexConverter.Engine.LuaLatex, Dox2LatexConverter.Engine.UpLatex)
        format <- List(Dox2LatexConverter.Format.Standard, Dox2LatexConverter.Format.Business)
        locale <- List("ja", "en")
      } yield (engine, format, locale)

      When("each requested locale is converted in turn")
      val outputs = choices.map { case (engine, format, locale) =>
        val converter = new Dox2LatexConverter(engine = engine, format = format)
        converter.setOutputLocale(Some(locale))
        locale -> converter.convert(document).take
      }

      Then("the table caption name follows the selected locale")
      outputs.foreach { case (locale, latex) =>
        latex should include (if (locale == "ja") "\\renewcommand{\\tablename}{表}" else "\\renewcommand{\\tablename}{Table}")
        latex should include ("\\caption{Measurements}")
      }
    }
    "emit the native appendix boundary and matching section reference" in {
      Given("a labeled appendix and a forward reference")
      val section = Section(List(Text("Method")), List(Section(List(Text("Detail")), Nil)))
      val document = Document(Head(), Body(List(
        Paragraph(List(NumberedReference("#app"))), AppendixMarker(""), SectionLabelMarker("app"), section
      )))
      val converter = new Dox2LatexConverter()
      converter.setOutputLocale(Some("ja"))

      When("the document is converted")
      val latex = converter.convert(document).take

      Then("the section uses native appendix numbering and its encoded label")
      latex should include ("付録\\ref{doxref-617070}")
      latex should include ("\\appendix")
      latex should include ("\\label{doxref-617070}")
      latex should include ("\\doxappendixtoc")
      latex should include ("\\tableofcontents")
      latex should include ("\\section{Method}")
      latex should include ("\\subsection{Detail}")
    }
    "number deep appendix descendants with separate native counters and contents entries" in {
      Given("nested appendix sections beyond subparagraph, with a labeled seventh-level target")
      val leaf = Section(List(Text("Seventh")), Nil, attributes = VectorMap("id" -> "deep"))
      val sixth = Section(List(Text("Sixth")), List(leaf))
      val fifth = Section(List(Text("Fifth")), List(sixth))
      val fourth = Section(List(Text("Fourth")), List(fifth))
      val third = Section(List(Text("Third")), List(fourth))
      val second = Section(List(Text("Second")), List(third))
      val root = Section(List(Text("Root")), List(second))
      val document = Document(Head(), Body(List(Paragraph(List(NumberedReference("#deep"))), AppendixMarker(""), root)))

      When("the appendix is projected to LaTeX")
      val latex = new Dox2LatexConverter().convert(document).take

      Then("every level composes its parent counter and the reference follows the target heading")
      latex should include ("\\setcounter{secnumdepth}{7}")
      latex should include ("\\setcounter{tocdepth}{7}")
      latex should include ("\\renewcommand{\\theparagraph}{\\thesubsubsection.\\arabic{paragraph}}")
      latex should include ("\\renewcommand{\\thesubparagraph}{\\theparagraph.\\arabic{subparagraph}}")
      latex should include ("\\newcounter{doxxxxxxx}[subparagraph]")
      latex should include ("\\newcounter{doxxxxxxxx}[doxxxxxxx]")
      latex should include ("\\csname thedoxxxxxxxx\\endcsname{\\csname thedoxxxxxxx\\endcsname.\\arabic{doxxxxxxxx}}")
      latex should include ("\\csname l@doxxxxxxxx\\endcsname{\\@dottedtocline{7}")
      latex should include ("\\csname toclevel@doxxxxxxxx\\endcsname{7}")
      latex should include ("\\paragraph{Fourth}")
      latex should include ("\\subparagraph{Fifth}")
      latex should include ("\\doxxxxxxx{Sixth}")
      latex should include ("\\doxxxxxxxx{Seventh}\n\\label{doxref-64656570}")
      latex should include ("\\ref{doxref-64656570}")
    }
    "exclude hidden tables and references from output and numbering" in {
      Given("a hidden captioned table containing an undefined reference and one visible table")
      val hidden = Table(None, TBody(List(TR(List(TD(NumberedReference("#missing")))))), None, None, None,
        Some(Caption("Hidden")), Some("hidden"), attributes = VectorMap("aria-hidden" -> "true"))
      val visible = Table(None, TBody(List(TR(List(TD("Visible"))))), None, None, None,
        Some(Caption("Visible caption")), Some("visible"))
      val document = Document(Head(), Body(List(hidden, Paragraph(List(NumberedReference("#visible"))), visible)))
      val converter = new Dox2LatexConverter()
      converter.setOutputLocale(Some("en"))

      When("the document is converted")
      val latex = converter.convert(document).take

      Then("the hidden table does not consume a native caption counter or require its missing target")
      latex should not include ("Hidden")
      latex should include ("\\caption{Visible caption}\\label{doxref-76697369626c65}")
      latex should include ("Table \\ref{doxref-76697369626c65}")
    }
    "leave contents absent when the document has no appendix" in {
      Given("a document with an ordinary section")
      val document = Document(Head(), Body(List(Section(List(Text("Main")), Nil))))

      When("the document is converted")
      val latex = new Dox2LatexConverter().convert(document).take

      Then("the existing ordinary section output has no appendix contents machinery")
      latex should include ("\\section{Main}")
      latex should not include ("\\tableofcontents")
      latex should not include ("\\doxappendixtoc")
    }

    "exclude references inside any decorative inline subtree" in {
      Given("a decorative bold span with an undefined reference next to visible prose")
      val hidden = Bold(List(NumberedReference("#missing")), attributes = VectorMap("role" -> "presentation"))
      val document = Document(Head(), Body(List(Paragraph(List(Text("visible"), hidden)))))

      When("the document is converted")
      val latex = new Dox2LatexConverter().convert(document).take

      Then("the excluded subtree neither resolves nor renders")
      latex should include ("visible")
      latex should not include ("missing")
      latex should not include ("\\textbf{")
    }
  }
}
