package org.smartdox.lexidox

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import LexiDoxModel._

/* @since Nov. 20, 2026 */
class LexiDoxModelSpec extends AnyWordSpec with Matchers with GivenWhenThen with ScalaCheckPropertyChecks {
  private val _span = Span("fixture.dox", Position(1, 1), Position(1, 5))

  private def _page(space: String, concept: String, iri: String): Page = Page(
    "simplemodeling-v1", space, "https://example.org/space/" + space,
    "https://example.org/term/work", concept, iri, "https://example.org/source/" + space,
    Vector(Label("作品", Some("ja"))), Vector(Label("作", Some("ja"))), None, None,
    Vector(Section("standard", "DEFINITION", "DEFINITION", Content("説明。\n", "説明。"), _span)), Vector.empty)

  "LexiDox reference resolution" should {
    "resolve in the selected Space and report every candidate without a wider retry" in {
      Given("two pages with the same Japanese label and distinct Concepts")
      val spaces = Vector(Space("sales", "https://example.org/space/sales"), Space("history", "https://example.org/space/history"))
      val pages = Vector(_page("sales", "https://example.org/concept/sales", "https://example.org/page/sales"),
        _page("history", "https://example.org/concept/history", "https://example.org/page/history"))
      val inputs = Vector(ReferenceInput("作品", _span, Some("sales"), Some("history")),
        ReferenceInput("作品", _span, None, None), ReferenceInput("missing", _span, None, Some("sales")))

      When("references use explicit, global and document scopes")
      val result = resolveReferences(spaces, pages, inputs)

      Then("explicit scope wins, ambiguity is sorted, and the missing reference stays failed")
      result.references.head.resolution shouldBe Resolved(Candidate("sales", pages.head.termIri, pages.head.conceptIri, pages.head.pageIri))
      result.diagnostics.map(_.code) shouldBe Vector("LEX_REFERENCE_AMBIGUOUS", "LEX_REFERENCE_UNDEFINED")
      result.diagnostics.head.candidates.map(_.space) shouldBe Vector("history", "sales")
      result.references(1).resolution shouldBe Failed(Vector(0))
      result.references(2).resolution shouldBe Failed(Vector(1))
    }
  }

  "LexiDox section resources" should {
    "remain distinct for distinct page IRIs and positions" in {
      Given("arbitrary page identifier strings")
      When("their UTF-8 bytes are encoded as section resources")
      Then("an appended character or a different position changes the resource")
      forAll { (page: String) =>
        LexiDoxGraph.sectionIri(page, 1) should not be LexiDoxGraph.sectionIri(page + "x", 1)
        LexiDoxGraph.sectionIri(page, 1) should not be LexiDoxGraph.sectionIri(page, 2)
      }
    }
  }

  "LexiDox profile validation" should {
    "retain the independent pattern classification and report missing requirements" in {
      Given("a process classified as a pattern with only a definition")
      val page = _page("sales", "https://example.org/concept/process", "https://example.org/page/process").
        copy(conceptType = Some("process"), knowledgeForm = Some("pattern"))

      When("the registered profile checks the page")
      val diagnostics = LexiDoxValidation.validatePage(page, _span, Vector.empty)

      Then("the missing required sections are errors and missing consequences is a warning")
      diagnostics.filter(_.code == "LEX_SECTION_REQUIRED").map(_.value) shouldBe
        Vector(Some("CONTEXT"), Some("PROBLEM"), Some("SOLUTION"))
      diagnostics.last.code shouldBe "LEX_SECTION_RECOMMENDED"
      diagnostics.last.severity shouldBe "warning"
    }
  }
}
