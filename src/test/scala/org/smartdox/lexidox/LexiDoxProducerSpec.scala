package org.smartdox.lexidox

import io.circe.parser.parse
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import LexiDoxModel._

/* @since Nov. 20, 2026 */
class LexiDoxProducerSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  private val _span = Span("entry.dox", Position(4, 1), Position(7, 1))

  private def _entry(space: String, concept: String, page: String): LexiDoxProducer.Entry = {
    val section = Section("standard", "DEFINITION", "DEFINITION", Content("See [work](https://example.org/).\n", "See work."), _span)
    LexiDoxProducer.Entry(Page("simplemodeling-v1", space, "https://example.org/space/" + space,
      "https://example.org/term/work", concept, page, "https://example.org/source/" + space,
      Vector(Label("作品", Some("ja"))), Vector.empty, None, None, Vector(section), Vector.empty), _span)
  }

  "The LexiDox producer model" should {
    "keep same-label pages separate and expose their ambiguity in the wire envelope" in {
      Given("two Spaces with separately identified pages")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales"),
        Space("history", "https://example.org/space/history")), Vector.empty)
      val entries = Vector(_entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales"),
        _entry("history", "https://example.org/concept/history", "https://example.org/page/history"))

      When("the producer validates the pages and resolves an unscoped label")
      val envelope = LexiDoxProducer.produce(config, entries, Vector(ReferenceInput("作品", _span, None, None)))
      val wire = parse(LexiDoxWire.render(envelope)).toOption.get.hcursor

      Then("both pages remain ordered and the reference fails with both sorted candidates")
      wire.get[String]("schema").toOption shouldBe Some("lexidox-knowledge/1")
      wire.downField("pages").focus.flatMap(_.asArray).map(_.size) shouldBe Some(2)
      envelope.diagnostics.map(_.code) shouldBe Vector("LEX_REFERENCE_AMBIGUOUS")
      envelope.diagnostics.head.candidates.map(_.space) shouldBe Vector("history", "sales")
      envelope.references.head.resolution shouldBe Failed(Vector(0))
      wire.downField("pages").downN(0).downField("sections").downN(0).downField("content").
        get[String]("source").toOption shouldBe Some("See [work](https://example.org/).\n")
    }

    "apply explicit and document scope without retrying a failed lookup" in {
      Given("two Spaces that define the same label and one preceding diagnostic")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales"),
        Space("history", "https://example.org/space/history")), Vector.empty)
      val entries = Vector(_entry("sales", "https://example.org/concept/shared", "https://example.org/page/sales"),
        _entry("history", "https://example.org/concept/shared", "https://example.org/page/history"))
      val preceding = Diagnostic("LEX_VERSION", "error", "invalid", Some(_span), Some("2"))
      val references = Vector(
        ReferenceInput("作品", _span, Some("history"), Some("sales")),
        ReferenceInput("作品", _span, None, Some("sales")),
        ReferenceInput("未知", _span, None, Some("sales")),
        ReferenceInput("作品", _span, Some("unknown"), Some("sales")))

      When("the producer resolves each occurrence")
      val envelope = LexiDoxProducer.produce(config, entries, references, Vector(preceding))

      Then("explicit scope wins, document scope is used, and failures point to their diagnostics")
      envelope.pages.map(_.conceptIri).distinct shouldBe Vector("https://example.org/concept/shared")
      envelope.pages.map(_.pageIri) shouldBe Vector("https://example.org/page/sales", "https://example.org/page/history")
      envelope.references.take(2).map(_.resolution).collect { case Resolved(candidate) => candidate.space } shouldBe
        Vector("history", "sales")
      envelope.references.drop(2).map(_.resolution) shouldBe Vector(Failed(Vector(1)), Failed(Vector(2)))
      envelope.diagnostics.map(_.code) shouldBe Vector("LEX_VERSION", "LEX_REFERENCE_UNDEFINED", "LEX_SPACE")
      envelope.diagnostics.drop(1).map(_.span) shouldBe Vector(Some(_span), Some(_span))
    }

    "reject a lexical reference with an empty term or visible text" in {
      Given("a known page and malformed lexical occurrences")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val entry = _entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales")
      val inputs = Vector(ReferenceInput("", _span, None, None, Some("visible")),
        ReferenceInput("作品", _span, None, None, Some("  ")))
      When("the producer resolves the occurrences")
      val envelope = LexiDoxProducer.produce(config, Vector(entry), inputs)
      Then("each occurrence fails with a source-located diagnostic and no resolved target")
      envelope.references.map(_.resolution) shouldBe Vector(Failed(Vector(0)), Failed(Vector(1)))
      envelope.diagnostics.map(_.code) shouldBe Vector("LEX_REFERENCE_UNDEFINED", "LEX_REFERENCE_UNDEFINED")
      envelope.diagnostics.map(_.span) shouldBe Vector(Some(_span), Some(_span))
    }

    "retain section provenance and reject duplicate page identities" in {
      Given("two entries claiming the same page and a pattern missing a recommended section")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val first = _entry("sales", "https://example.org/concept/a", "https://example.org/page/a")
      val sections = Vector("DEFINITION", "CONTEXT", "PROBLEM", "SOLUTION").map { name =>
        Section("standard", name, name, Content("text\n", "text"), _span)
      }
      val pattern = first.copy(page = first.page.copy(knowledgeForm = Some("pattern"), sections = sections))
      val duplicate = _entry("sales", "https://example.org/concept/b", "https://example.org/page/a")

      When("the producer validates the entries")
      val envelope = LexiDoxProducer.produce(config, Vector(pattern, duplicate), Vector.empty)

      Then("the valid pattern is kept and the later identity is rejected with source evidence")
      envelope.pages.map(_.pageIri) shouldBe Vector("https://example.org/page/a")
      envelope.pages.head.sections.map(_.span) shouldBe Vector.fill(4)(_span)
      envelope.diagnostics.map(_.code) should contain ("LEX_SECTION_RECOMMENDED")
      val duplicates = envelope.diagnostics.filter(_.code == "LEX_DUPLICATE")
      duplicates.nonEmpty shouldBe true
      duplicates.foreach(_.related should contain (_span))
    }

    "reject malformed authored classification aliases at their declarations" in {
      Given("both classification spellings with a value containing whitespace")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")),
        Vector(SourceDocument("work.dox", "https://example.org/source/work")))
      Vector("concept_type", "term_type").foreach { key =>
        val source = "Work\n====\n\n# HEAD\n\nlexidox {\n version = 1\n profile = \"simplemodeling-v1\"\n space = \"sales\"\n term_iri = \"https://example.org/term/work\"\n concept_iri = \"https://example.org/concept/work\"\n page_iri = \"https://example.org/page/work\"\n " + key + " = \"two words\"\n}\n\n# DEFINITION\n\nA work.\n"
        val document = org.smartdox.parser.Dox2Parser.parse(source).asInstanceOf[org.smartdox.Document]
        When("the authored metadata is converted")
        val result = LexiDoxDocumentAdapter.convert(config, Vector(LexiDoxDocumentAdapter.Input("work.dox", document)))
        Then("the declaration is rejected at its value location")
        result.entries shouldBe empty
        val diagnostic = result.diagnostics.find(_.value.contains("two words")).get
        diagnostic.code shouldBe "LEX_METADATA_CONFLICT"
        diagnostic.span.map(_.start.line) shouldBe Some(13)
      }
    }

    "leave a required-section location absent when the source has no title location" in {
      Given("an entry without a parser-supplied title location")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val entry = _entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales")
      val input = entry.copy(page = entry.page.copy(sections = Vector.empty), hasAuthoredTitle = false)
      When("the producer validates its required sections")
      val envelope = LexiDoxProducer.produce(config, Vector(input), Vector.empty)
      Then("the diagnostic does not invent a title location")
      envelope.diagnostics.find(_.code == "LEX_SECTION_REQUIRED").get.span shouldBe None
    }

    "round-trip optional extension members and reject an unsupported schema" in {
      Given("a v1 envelope carrying unknown envelope and page extension members")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val produced = LexiDoxProducer.produce(config,
        Vector(_entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales")), Vector.empty)
      val extended = produced.copy(
        pages = produced.pages.map(_.copy(extensions = Vector("presentation" -> io.circe.Json.obj("theme" -> io.circe.Json.fromString("classic"))))),
        extensions = Vector("future" -> io.circe.Json.fromValues(Vector(io.circe.Json.fromInt(1), io.circe.Json.fromInt(2)))))

      When("the v1 wire is read and rendered again")
      val decoded = LexiDoxWire.read(LexiDoxWire.render(extended))

      Then("the unknown members retain their JSON values and the major version is checked")
      decoded shouldBe Right(extended)
      decoded.map(LexiDoxWire.render).map(parse(_).toOption) shouldBe Right(parse(LexiDoxWire.render(extended)).toOption)
      LexiDoxWire.read("{\"schema\":\"lexidox-knowledge/2\",\"spaces\":[],\"pages\":[],\"references\":[],\"diagnostics\":[]}").isLeft shouldBe true
      LexiDoxWire.read("{\"schema\":\"lexidox-knowledge/1\",\"schema\":\"lexidox-knowledge/1\"}").isLeft shouldBe true
    }

    "preserve nested extensions and reject null optional members" in {
      Given("a valid envelope with extensions on nested wire objects")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val entry = _entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales")
      val envelope = LexiDoxProducer.produce(config, Vector(entry), Vector.empty)
      val wire = LexiDoxWire.render(envelope).
        replace("\"id\":\"sales\"", "\"future_space\":1,\"id\":\"sales\"").
        replace("\"text\":\"作品\"", "\"future_label\":true,\"text\":\"作品\"").
        replace("\"format\":\"smartdox-source/1\"", "\"future_content\":{\"x\":1},\"format\":\"smartdox-source/1\"").
        replace("\"line\":4", "\"future_position\":\"x\",\"line\":4")
      When("the envelope is read and rendered")
      val decoded = LexiDoxWire.read(wire)
      Then("each nested extension survives")
      decoded.map(LexiDoxWire.render).map(parse(_).toOption) shouldBe Right(parse(wire).toOption)
      LexiDoxWire.read(wire.replace("\"language\":\"ja\"", "\"language\":null")).isLeft shouldBe true
      LexiDoxWire.read(wire.replace("\"sections\":", "\"concept_type\":null,\"sections\":")).isLeft shouldBe true
    }

    "retain nested extensions for edited pages using unique page identities" in {
      Given("two decoded pages with distinct identities and nested extensions")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val first = _entry("sales", "https://example.org/concept/first", "https://example.org/page/first")
      val second = _entry("sales", "https://example.org/concept/second", "https://example.org/page/second")
      val entries = Vector(first.copy(page = first.page.copy(titles = Vector(Label("first")))),
        second.copy(page = second.page.copy(termIri = "https://example.org/term/second", titles = Vector(Label("second")))))
      val wire = LexiDoxWire.render(LexiDoxProducer.produce(config, entries, Vector.empty)).
        replace("\"text\":\"first\"", "\"future_label\":\"first-extension\",\"text\":\"first\"").
        replace("\"text\":\"second\"", "\"future_label\":\"second-extension\",\"text\":\"second\"").
        replace("\"format\":\"smartdox-source/1\"", "\"future_content\":true,\"format\":\"smartdox-source/1\"")
      val decoded = LexiDoxWire.read(wire).toOption.get

      When("a known field and labels are edited, pages are reordered, and another is replaced")
      val edited = decoded.pages.head.copy(conceptType = Some("process"),
        titles = decoded.pages.head.titles :+ Label("added"))
      val replacement = decoded.pages(1).copy(pageIri = "https://example.org/page/replacement")
      val result = parse(LexiDoxWire.render(decoded.copy(pages = Vector(decoded.pages(1), edited, replacement)))).toOption.get.hcursor

      Then("unchanged nested values follow only their unique page identity")
      result.downField("pages").downN(0).downField("titles").downN(0).get[String]("future_label").toOption shouldBe Some("second-extension")
      result.downField("pages").downN(1).downField("titles").downN(0).get[String]("future_label").toOption shouldBe Some("first-extension")
      result.downField("pages").downN(1).downField("titles").downN(1).get[String]("future_label").toOption shouldBe None
      result.downField("pages").downN(1).downField("sections").downN(0).downField("content").get[Boolean]("future_content").toOption shouldBe Some(true)
      result.downField("pages").downN(2).downField("titles").downN(0).get[String]("future_label").toOption shouldBe None
      val duplicate = parse(LexiDoxWire.render(decoded.copy(pages = Vector(edited, edited)))).toOption.get.hcursor
      duplicate.downField("pages").downN(0).downField("titles").downN(0).get[String]("future_label").toOption shouldBe None
      duplicate.downField("pages").downN(1).downField("titles").downN(0).get[String]("future_label").toOption shouldBe None
    }

    "reject an invalid failed resolution and preserve nested typed metadata" in {
      Given("a page with nested ordered metadata and a failed reference")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val entry = _entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales")
      val metadata = Vector(Property("extra", Vector(ObjectValue(Vector(Property("x", Vector(NumberValue(BigDecimal(3)))))))))
      val envelope = LexiDoxProducer.produce(config, Vector(entry.copy(page = entry.page.copy(metadata = metadata))),
        Vector(ReferenceInput("absent", _span, None, None)))
      val wire = LexiDoxWire.render(envelope)

      When("the producer reads its interchange")
      val decoded = LexiDoxWire.read(wire)

      Then("the ordered values and diagnostic indexes survive and empty failure indexes are rejected")
      decoded shouldBe Right(envelope)
      LexiDoxWire.read(wire.replace("\"diagnostic_indexes\":[0]", "\"diagnostic_indexes\":[]")).isLeft shouldBe true
    }

    "project one ordered graph into Turtle and JSON-LD" in {
      Given("a page with a Concept distinct from its Term")
      val config = Configuration(Vector(Space("sales", "https://example.org/space/sales")), Vector.empty)
      val envelope = LexiDoxProducer.produce(config,
        Vector(_entry("sales", "https://example.org/concept/sales", "https://example.org/page/sales#fragment")), Vector.empty)

      When("the producer serializes both graph formats")
      val triples = LexiDoxGraph.triples(envelope)
      val turtle = LexiDoxGraph.turtle(envelope)
      val jsonld = parse(LexiDoxGraph.jsonLd(envelope)).toOption.get

      Then("both serializations describe the generated section and all graph triples")
      val section = LexiDoxGraph.sectionIri("https://example.org/page/sales#fragment", 1)
      turtle should include (section)
      jsonld.noSpaces should include (section)
      jsonld.asArray.map(_.size) shouldBe Some(triples.size)
      triples should contain (LexiDoxGraph.Triple("https://example.org/page/sales#fragment",
        "https://www.simplemodeling.org/lexidox/ontology/1#concept", LexiDoxGraph.Resource("https://example.org/concept/sales")))
    }
  }
}
