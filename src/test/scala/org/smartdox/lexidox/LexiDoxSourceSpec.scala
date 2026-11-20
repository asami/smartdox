package org.smartdox.lexidox

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox.{Document, Dox, Html5Inline}
import org.smartdox.parser.{Dox2Parser, MarkdownDocumentParser}

/* @since Nov. 20, 2026 */
class LexiDoxSourceSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "LexiDox source retention" should {
    "recognize lexical references in an opted-in SmartDox document" in {
      Given("a document with a LexiDox HEAD and an explicit scoped lexical reference")
      val source = "参照\n===\n\n# HEAD\n\nlexidox { version = 1, space = \"sales\" }\n\n# 本文\n\n<lexiref term=\"作品\" space=\"history\">表示</lexiref>\n"
      def _references_(dox: Dox): Vector[Html5Inline] =
        dox match {
          case reference: Html5Inline if reference.name == "lexiref" => Vector(reference)
          case other => other.elements.toVector.flatMap(_references_)
        }

      When("the ordinary parser reads the source")
      val document = Dox2Parser.parse(source).asInstanceOf[Document]
      val references = _references_(document)

      Then("the inline node retains its authored label, scope and visible content")
      references.size shouldBe 1
      references.head.attributes.get("term") shouldBe Some("作品")
      references.head.attributes.get("space") shouldBe Some("history")
      references.head.toPlainText shouldBe "表示"
      val events = document.head.metadata.lexidoxSource.toVector.flatMap(_.occurrences)
      events.size shouldBe 1
      events.head.term shouldBe Some("作品")
      events.head.space shouldBe Some("history")
      events.head.start.flatMap(_.line) shouldBe Some(10)
      events.head.end.flatMap(_.line) shouldBe Some(10)
      LexiDoxReferences.collect("reference.dox", document).map(_.size) shouldBe Right(1)
    }

    "retain physical positions across a joined paragraph" in {
      Given("the portable three-line source, with either LF or CRLF line endings")
      val source = new String(java.nio.file.Files.readAllBytes(
        java.nio.file.Paths.get("src/test/resources/lexidox/spaces/reference.dox")), java.nio.charset.StandardCharsets.UTF_8)
      for (input <- Vector(source, source.replace("\n", "\r\n"))) {
        When("the ordinary parser retains its lexical references")
        val document = Dox2Parser.parse(input).asInstanceOf[Document]
        val references = LexiDoxReferences.collect("spaces/reference.dox", document).toOption.get
        Then("every reference has the physical source span and authored scope")
        references.map(_.span.start) shouldBe Vector(LexiDoxModel.Position(10, 5),
          LexiDoxModel.Position(11, 5), LexiDoxModel.Position(12, 5))
        references.map(_.span.end) shouldBe Vector(LexiDoxModel.Position(10, 36),
          LexiDoxModel.Position(11, 52), LexiDoxModel.Position(12, 36))
        references.map(_.explicitSpace) shouldBe Vector(None, Some("history"), None)
        references.map(_.label) shouldBe Vector("作品", "作品", "未知")
      }
    }

    "retain repeated references after supplementary characters on joined lines" in {
      Given("identical references following an astral character on consecutive physical lines")
      val tag = "<lexiref term=\"作品\">作品</lexiref>"
      val source = "参照\n===\n\n# HEAD\n\nlexidox { version = 1, space = \"sales\" }\n\n# 本文\n\n😀: " + tag + "。\n😀: " + tag + "。\n"
      When("the ordinary parser reads the source")
      val references = LexiDoxReferences.collect("repeated.dox", Dox2Parser.parse(source).asInstanceOf[Document]).toOption.get
      Then("both occurrences retain distinct code-point-based physical positions")
      references.map(_.span.start) shouldBe Vector(LexiDoxModel.Position(10, 4), LexiDoxModel.Position(11, 4))
      references.map(_.span.end) shouldBe Vector(LexiDoxModel.Position(10, 35), LexiDoxModel.Position(11, 35))
    }

    "retain physical spans in joined English, split tags and quotations" in {
      Given("logical lines with a synthesized separator, a retained newline, and quotation syntax")
      val header = "参照\n===\n\n# HEAD\n\nlexidox { version = 1, space = \"sales\" }\n\n# 本文\n\n"
      val tag = "<lexiref term=\"作品\">作品</lexiref>"
      val cases = Vector(
        ("Alpha " + tag + ".\n  beta " + tag + ".\n", Vector((10, 7, 10, 38), (11, 8, 11, 39))),
        ("Alpha " + tag + ".\n  beta " + tag + ".\nGamma " + tag + ".\n", Vector((10, 7, 10, 38), (11, 8, 11, 39), (12, 7, 12, 38))),
        ("販売: " + tag.replace(">作品", ">\n作品") + "。\n文学: " + tag + "。\n", Vector((10, 5, 11, 13), (12, 5, 12, 36))),
        ("> 販売: " + tag + "。\n文学: " + tag + "。\n", Vector((10, 7, 10, 38), (11, 5, 11, 36)))
      )
      for ((body, expected) <- cases; ending <- Vector("\n", "\r\n")) {
        When("the ordinary parser reads each physical-line variant")
        val document = Dox2Parser.parse((header + body).replace("\n", ending)).asInstanceOf[Document]
        val references = LexiDoxReferences.collect("variant.dox", document).toOption.get
        Then("each occurrence identifies its exact physical start and end")
        references.map(x => (x.span.start.line, x.span.start.column, x.span.end.line, x.span.end.column)) shouldBe expected
      }
    }

    "retain CommonMark lexical occurrence locations without changing its inline tree" in {
      Given("front matter, inline markup and a code span containing similar text")
      val source = "---\nlexidox:\n  version: 1\n  space: sales\n---\n\nprefix <lexiref term=\"作品\">表示</lexiref> and `<lexiref term=\"x\">`\n"

      When("the normal Markdown document parser reads it")
      val document = MarkdownDocumentParser.parse(Dox2Parser.Config.markdown, source)
      val result = LexiDoxReferences.collect("reference.md", document)

      Then("the sidecar identifies only the parsed lexical reference at its original position")
      result.map(_.size) shouldBe Right(1)
      result.toOption.get.head.label shouldBe "作品"
      result.toOption.get.head.span.start shouldBe LexiDoxModel.Position(7, 8)
      result.toOption.get.head.documentSpace shouldBe Some("sales")
    }

    "retain lexical reference spans inside a Markdown HTML block" in {
      Given("an opted-in Markdown source containing a raw HTML block")
      val source = "---\nlexidox:\n  version: 1\n  space: sales\n---\n\n<div>\n<lexiref term=\"作品\">表示</lexiref>\n</div>\n"
      When("the normal Markdown parser projects the source")
      val document = MarkdownDocumentParser.parse(Dox2Parser.Config.markdown, source)
      val result = LexiDoxReferences.collect("block.md", document)
      Then("the parsed reference uses the original opening and closing positions")
      result.map(_.size) shouldBe Right(1)
      result.toOption.get.head.span.start shouldBe LexiDoxModel.Position(8, 1)
      result.toOption.get.head.label shouldBe "作品"
    }

    "retain authored titles and aliases for lexical resolution" in {
      Given("a glossary page with a localized title and ordered metadata aliases")
      val source = "Work｜作品\n===========\n\n# HEAD\n\naliases = [\"old term\", \"旧用語\"]\nlexidox {\n version = 1\n profile = \"simplemodeling-v1\"\n space = \"sales\"\n term_iri = \"https://example.org/term/work\"\n concept_iri = \"https://example.org/concept/work\"\n page_iri = \"https://example.org/page/work\"\n}\n\n# DEFINITION\n\nA work.\n"
      val document = Dox2Parser.parse(source).asInstanceOf[Document]
      val config = LexiDoxModel.Configuration(
        Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("work.dox", "https://example.org/source/work")))

      When("the parsed source is converted to a lexical page")
      val result = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.dox", document)))

      Then("localized titles and authored aliases remain available without guessed identities")
      result.diagnostics shouldBe Vector.empty
      val page = result.entries.head.page
      page.titles.map(_.text) should contain allOf ("Work", "作品")
      page.titles.flatMap(_.language) should contain allOf ("en", "ja")
      page.aliases.map(_.text) should contain allOf ("old term", "旧用語")
      val localizedsource = source.replace("aliases = [\"old term\", \"旧用語\"]",
        "aliases { en = [\"old term\"], ja = [\"旧用語\"] }")
      val localizeddoc = Dox2Parser.parse(localizedsource).asInstanceOf[Document]
      val localized = LexiDoxDocumentAdapter.convert(config,
        Vector(LexiDoxDocumentAdapter.Input("work.dox", localizeddoc))).entries.head.page
      localized.aliases should contain (LexiDoxModel.Label("old term", Some("en")))
      localized.aliases should contain (LexiDoxModel.Label("旧用語", Some("ja")))
      val envelope = LexiDoxProducer.produce(config, result.entries,
        Vector(LexiDoxModel.ReferenceInput("旧用語", result.entries.head.titleSpan, None, Some("sales"))))
      envelope.references.head.resolution shouldBe a [LexiDoxModel.Resolved]
    }

    "project an opted-in Markdown page with original heading boundaries" in {
      Given("a Markdown page with explicit identities and marked-up definition content")
      val source = "---\ntitle: Work\nlexidox:\n  version: 1\n  profile: simplemodeling-v1\n  space: sales\n  term_iri: https://example.org/term/work\n  concept_iri: https://example.org/concept/work\n  page_iri: https://example.org/page/work\n---\n\n# DEFINITION\n\nSee [work](https://example.org/work).\n"
      val document = MarkdownDocumentParser.parse(Dox2Parser.Config.markdown, source)
      val config = LexiDoxModel.Configuration(Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("work.md", "https://example.org/source/work")))
      When("the parsed Markdown page is converted")
      val result = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.md", document)))
      Then("its standard section carries the original body and heading line")
      result.diagnostics shouldBe Vector.empty
      val section = result.entries.head.page.sections.head
      section.name shouldBe "DEFINITION"
      section.span.start shouldBe LexiDoxModel.Position(12, 1)
      section.content.source should include ("See [work](https://example.org/work).")
    }

    "report duplicate identity declarations at their actual HEAD locations" in {
      Given("an opted-in page repeating a Term identity and an unrelated property")
      val source = "Work\n====\n\n# HEAD\n\nextra = one\nextra = two\nlexidox {\n version = 1\n profile = \"simplemodeling-v1\"\n space = \"sales\"\n term_iri = \"https://example.org/term/first\"\n term_iri = \"https://example.org/term/second\"\n concept_iri = \"https://example.org/concept/work\"\n page_iri = \"https://example.org/page/work\"\n}\n\n# DEFINITION\n\nA work.\n"
      val document = Dox2Parser.parse(source).asInstanceOf[Document]
      val config = LexiDoxModel.Configuration(Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("work.dox", "https://example.org/source/work")))
      When("the producer converts the parser-retained declarations")
      val result = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.dox", document)))
      Then("the later identity key and first identity key are reported, while ordinary repeats remain data")
      val duplicate = result.diagnostics.filter(_.code == "LEX_DUPLICATE")
      duplicate.size shouldBe 1
      duplicate.head.value shouldBe Some("term_iri")
      duplicate.head.span.map(_.start) shouldBe Some(LexiDoxModel.Position(13, 2))
      duplicate.head.related.map(_.start) shouldBe Vector(LexiDoxModel.Position(12, 2))
      result.entries shouldBe empty
    }

    "report invalid identity values at their YAML source location" in {
      Given("an opted-in Markdown page with an invalid Term identity")
      val source = "---\ntitle: Work\nlexidox:\n  version: 1\n  profile: simplemodeling-v1\n  space: sales\n  term_iri: relative-term\n  concept_iri: https://example.org/concept/work\n  page_iri: https://example.org/page/work\n---\n\n# DEFINITION\n\nA work.\n"
      val document = MarkdownDocumentParser.parse(Dox2Parser.Config.markdown, source)
      val config = LexiDoxModel.Configuration(Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("work.md", "https://example.org/source/work")))
      When("the producer validates the retained metadata")
      val result = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.md", document)))
      Then("the offending value and its actual line and column are retained")
      val diagnostic = result.diagnostics.find(_.code == "LEX_IDENTITY").get
      diagnostic.value shouldBe Some("relative-term")
      diagnostic.span.map(_.start) shouldBe Some(LexiDoxModel.Position(7, 13))
      result.entries shouldBe empty
    }

    "locate a missing required section at the authored Dox title" in {
      Given("a glossary title following leading blank lines and a page lacking DEFINITION")
      val source = "\n\nWork\n====\n\n# HEAD\n\nlexidox {\n version = 1\n profile = \"simplemodeling-v1\"\n space = \"sales\"\n term_iri = \"https://example.org/term/work\"\n concept_iri = \"https://example.org/concept/work\"\n page_iri = \"https://example.org/page/work\"\n}\n\n# CONTEXT\n\nA context.\n"
      val document = Dox2Parser.parse(source).asInstanceOf[Document]
      val config = LexiDoxModel.Configuration(Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("work.dox", "https://example.org/source/work")))
      When("the page is projected and validated")
      val converted = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.dox", document)))
      val envelope = LexiDoxProducer.produce(config, converted.entries, Vector.empty, converted.diagnostics)
      Then("the required-section error points to the title itself")
      val diagnostic = envelope.diagnostics.find(_.code == "LEX_SECTION_REQUIRED").get
      diagnostic.span.map(_.start) shouldBe Some(LexiDoxModel.Position(3, 1))
      diagnostic.span.map(_.end) shouldBe Some(LexiDoxModel.Position(3, 5))
    }

    "locate a missing required section at a YAML title value" in {
      Given("an opted-in Markdown page with an authored front-matter title")
      val source = "---\ntitle: Work\nlexidox:\n  version: 1\n  profile: simplemodeling-v1\n  space: sales\n  term_iri: https://example.org/term/work\n  concept_iri: https://example.org/concept/work\n  page_iri: https://example.org/page/work\n---\n\n# CONTEXT\n\nA context.\n"
      val document = MarkdownDocumentParser.parse(Dox2Parser.Config.markdown, source)
      val config = LexiDoxModel.Configuration(Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("work.md", "https://example.org/source/work")))
      When("the page is projected and validated")
      val converted = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.md", document)))
      val envelope = LexiDoxProducer.produce(config, converted.entries, Vector.empty, converted.diagnostics)
      Then("the diagnostic identifies the authored YAML title value")
      val diagnostic = envelope.diagnostics.find(_.code == "LEX_SECTION_REQUIRED").get
      diagnostic.span.map(_.start) shouldBe Some(LexiDoxModel.Position(2, 8))
      diagnostic.span.map(_.end) shouldBe Some(LexiDoxModel.Position(2, 12))
    }

    "point cross-page collisions to both authored identity declarations" in {
      Given("two pages claiming the same page and Space-scoped Term")
      def _source_(title: String) = title + "\n====\n\n# HEAD\n\nlexidox {\n version = 1\n profile = \"simplemodeling-v1\"\n space = \"sales\"\n term_iri = \"https://example.org/term/work\"\n concept_iri = \"https://example.org/concept/work\"\n page_iri = \"https://example.org/page/work\"\n}\n\n# DEFINITION\n\nA work.\n"
      val first = _source_("First")
      val second = _source_("Second")
      val config = LexiDoxModel.Configuration(Vector(LexiDoxModel.Space("sales", "https://example.org/space/sales")),
        Vector(LexiDoxModel.SourceDocument("first.dox", "https://example.org/source/first"),
          LexiDoxModel.SourceDocument("second.dox", "https://example.org/source/second")))
      val inputs = Vector(LexiDoxDocumentAdapter.Input("first.dox", Dox2Parser.parse(first).asInstanceOf[Document]),
        LexiDoxDocumentAdapter.Input("second.dox", Dox2Parser.parse(second).asInstanceOf[Document]))
      When("the producer validates both entries")
      val converted = LexiDoxDocumentAdapter.convert(config, inputs)
      val envelope = LexiDoxProducer.produce(config, converted.entries, Vector.empty, converted.diagnostics)
      Then("both collisions identify the later declaration and the first as related")
      val duplicates = envelope.diagnostics.filter(_.code == "LEX_DUPLICATE")
      duplicates.size shouldBe 2
      val term = duplicates.find(_.value.contains("https://example.org/term/work")).get
      val page = duplicates.find(_.value.contains("https://example.org/page/work")).get
      term.span.map(_.start) shouldBe Some(LexiDoxModel.Position(10, 13))
      term.span.map(_.source) shouldBe Some("second.dox")
      term.related.map(_.start) shouldBe Vector(LexiDoxModel.Position(10, 13))
      term.related.map(_.source) shouldBe Vector("first.dox")
      page.span.map(_.start) shouldBe Some(LexiDoxModel.Position(12, 13))
      page.related.map(_.start) shouldBe Vector(LexiDoxModel.Position(12, 13))
      page.related.map(_.source) shouldBe Vector("first.dox")
    }

    "retain the exact opted-in input and leave legacy input unmarked" in {
      Given("a glossary source with Japanese text, markup and a LexiDox version")
      val source = "作品\n===\n\n# HEAD\n\nlexidox { version = 1 }\n\n# DEFINITION\n\n[作品](https://example.org/)\n"
      val legacy = "作品\n===\n\n# DEFINITION\n\n作品。\n"

      When("the ordinary SmartDox parser reads both documents")
      val opted = Dox2Parser.parse(source).asInstanceOf[Document]
      val ordinary = Dox2Parser.parse(legacy).asInstanceOf[Document]

      Then("the opted-in metadata keeps the exact source and legacy metadata has no attachment")
      opted.head.metadata.lexidoxSource.map(_.source) shouldBe Some(source)
      ordinary.head.metadata.lexidoxSource shouldBe None
    }
  }
}
