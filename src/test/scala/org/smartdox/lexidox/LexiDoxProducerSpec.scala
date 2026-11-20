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
