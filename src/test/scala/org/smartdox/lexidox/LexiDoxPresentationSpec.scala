package org.smartdox.lexidox

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import LexiDoxModel._
import LexiDoxPresentation._

class LexiDoxPresentationSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  private val _span = Span("presentation/retry.dox", Position(1, 1), Position(1, 2))
  private val _original = Selector("titles", "en", "Retry", _span)
  private val _japanese = Selector("titles", "ja", "再試行", _span)
  private val _established = Selector("aliases", "ja", "リトライ", _span)
  private val _alternative = Selector("aliases", "ja", "再試行パターン", _span)
  private val _page = Page("simplemodeling-v1", "software-architecture", "https://example.org/space/software-architecture",
    "https://example.org/term/retry", "https://example.org/concept/retry", "https://example.org/page/retry",
    "https://example.org/source/retry", Vector(Label("Retry", Some("en")), Label("再試行", Some("ja"))),
    Vector(Label("リトライ", Some("ja")), Label("再試行パターン", Some("ja"))), None, None, Vector.empty, Vector.empty)
  private val _presentation = Presentation(1, _original, "named-pattern", _span, Vector(_japanese), Some(_established),
    Vector(Preference("en", _alternative, _span)), canonicalPresent = true, preferencesPresent = true)

  "Presentation selection" should {
    "apply explicit profile priorities while preserving semantic label binding" in {
      Given("the authored English and Japanese Retry labels")
      When("each profile selects with an English document language")
      Then("the three profiles select their declared candidates")
      select(_page, _presentation, Some("original"), "en").map(_.text) shouldBe Some("Retry")
      select(_page, _presentation, Some("established-japanese"), "en").map(_.text) shouldBe Some("リトライ")
      select(_page, _presentation, Some("japanese"), "en").map(_.text) shouldBe Some("再試行")
      bind(_page.copy(titles = _page.titles.reverse), _original).map(_.text) shouldBe Some("Retry")
      bind(_page.copy(titles = _page.titles :+ Label("Retry", Some("EN"))), _original) shouldBe None
    }
    "match complete document language tags without regional fallback" in {
      Given("a regional preference and no neutral Japanese canonical selector")
      val presentation = _presentation.copy(canonical = Vector.empty,
        preferences = Vector(Preference("ja-JP", _alternative, _span)))
      When("the Japanese profile selects for regional and neutral document languages")
      Then("only the exact regional tag uses its preference")
      select(_page, presentation, Some("japanese"), "JA-jp").map(_.text) shouldBe Some("再試行パターン")
      select(_page, presentation, Some("japanese"), "ja").map(_.text) shouldBe Some("Retry")
    }
    "keep ordinary terms without a configured profile in the baseline behavior" in {
      Given("an ordinary term")
      When("no profile is configured")
      Then("no presentation label is selected")
      select(_page, _presentation.copy(role = "ordinary-term"), None, "en") shouldBe None
    }
  }
  "Presentation source validation" should {
    "retain every repeated nested declaration and its first location" in {
      Given("three role members and repeated fields inside a selector")
      val source = """lexidox {
        |  presentation {
        |    version = 1
        |    original = { collection = titles, language = en, text = Retry, text = Retry }
        |    role = named-pattern
        |    role = named-pattern
        |    role = named-pattern
        |  }
        |}""".stripMargin
      val declarations = LexiDoxOrderedProperties.declarations(source).get

      When("the producer validates the pre-merge declarations")
      val result = parse(_page, declarations, 1, "retry.dox")

      Then("the presentation is rejected and later members refer to the first key")
      result._1 shouldBe None
      val duplicates = result._2.filter(_.code == "LEX_PRESENTATION_DUPLICATE")
      duplicates.map(_.value) shouldBe Vector(Some("role"), Some("role"), Some("text"))
      duplicates.take(2).map(_.related.head.start.line) shouldBe Vector(5, 5)
      duplicates.take(2).map(_.span.get.start.line) shouldBe Vector(6, 7)
      duplicates.last.related.head.start.line shouldBe 4
    }
    "report repeated presentation blocks and nested preference fields before merging" in {
      Given("two presentation blocks and a repeated selector member inside a preference")
      val source = """lexidox {
        |  presentation {
        |    version = 1
        |    original = { collection = titles, language = en, text = Retry }
        |    role = named-pattern
        |    preferences = [ { document_language = en, label = { collection = titles, language = en, language = en, text = Retry } } ]
        |  }
        |  presentation { version = 1, original = { collection = titles, language = en, text = Retry }, role = named-pattern }
        |}""".stripMargin
      When("the original declarations are checked")
      val result = parse(_page, LexiDoxOrderedProperties.declarations(source).get, 1, "retry.dox")
      Then("both duplicates retain their later and first key locations")
      result._1 shouldBe None
      val duplicates = result._2.filter(_.code == "LEX_PRESENTATION_DUPLICATE")
      duplicates.map(_.value) shouldBe Vector(Some("presentation"), Some("language"))
      duplicates.map(_.span.get.start.line) shouldBe Vector(8, 6)
      duplicates.map(_.related.head.start.line) shouldBe Vector(2, 6)
      duplicates.last.span.get.start.column should be > duplicates.last.related.head.start.column
    }
    "locate missing, null, invalid and unsupported source declarations" in {
      Given("a presentation block with individual invalid declarations")
      val missing = "lexidox {\n  presentation {\n    version = 1\n    role = ordinary-term\n  }\n}"
      val badversion = "lexidox {\n  presentation {\n    version = null\n    original = { collection = titles, language = en, text = Retry }\n    role = ordinary-term\n  }\n}"
      val unsupported = badversion.replace("version = null", "version = 2")
      When("each raw declaration is checked")
      val missingresult = parse(_page, LexiDoxOrderedProperties.declarations(missing).get, 1, "retry.dox")._2
      val nullresult = parse(_page, LexiDoxOrderedProperties.declarations(badversion).get, 1, "retry.dox")._2
      val versionresult = parse(_page, LexiDoxOrderedProperties.declarations(unsupported).get, 1, "retry.dox")._2
      Then("missing members point to the block and bad versions point to their own value")
      missingresult.map(x => (x.code, x.value, x.span.get.start, x.span.get.end)) shouldBe
        Vector(("LEX_PRESENTATION_METADATA", Some("original"), Position(2, 3), Position(2, 15)))
      nullresult.map(x => (x.code, x.value, x.span.get.start, x.span.get.end)) shouldBe
        Vector(("LEX_PRESENTATION_METADATA", Some("null"), Position(3, 15), Position(3, 19)))
      versionresult.map(x => (x.code, x.value, x.span.get.start, x.span.get.end)) shouldBe
        Vector(("LEX_PRESENTATION_VERSION", Some("2"), Position(3, 15), Position(3, 16)))
    }
    "locate nested missing members at the presentation declaration" in {
      Given("a selector and a preference with missing required members")
      val source = "lexidox {\n  presentation {\n    version = 1\n    original = { collection = titles, language = en }\n    role = ordinary-term\n    preferences = [ { document_language = en, label = { collection = titles, text = Retry } } ]\n  }\n}"
      When("the authored presentation is parsed")
      val diagnostics = parse(_page, LexiDoxOrderedProperties.declarations(source).get, 1, "retry.dox")._2
      Then("each missing member points to the presentation key")
      diagnostics.map(x => (x.value, x.span.get.start, x.span.get.end)) shouldBe
        Vector((Some("text"), Position(2, 3), Position(2, 15)),
          (Some("language"), Position(2, 3), Position(2, 15)))
    }
    "diagnose dotted assignments in source order" in {
      Given("dotted declarations before, after, and inside a presentation block")
      val block = "presentation { version = 1, original = { collection = titles, language = en, text = Retry }, role = ordinary-term }"
      val after = "lexidox {\n  " + block + "\n  presentation.role = named-pattern\n}"
      val before = "lexidox {\n  presentation.role = named-pattern\n  " + block + "\n}"
      val nested = "lexidox { presentation { version = 1, original = { collection = titles, language = en, text = Retry }, original.language = ja, role = ordinary-term } }"
      val standalone = "lexidox { presentation.role = ordinary-term }"
      When("the premerge declarations are checked")
      val results = Vector(after, before, nested, standalone).map(x => parse(_page, LexiDoxOrderedProperties.declarations(x).get, 1, "retry.dox"))
      Then("duplicates retain later and first keys and unsupported dotted paths are diagnosed")
      results.foreach(_._1 shouldBe None)
      val duplicates = results.take(3).map(_._2.find(_.code == "LEX_PRESENTATION_DUPLICATE").get)
      duplicates.map(_.value) shouldBe Vector(Some("role"), Some("role"), Some("language"))
      duplicates.map(_.related.size) shouldBe Vector(1, 1, 1)
      duplicates(0).span.get.start.line shouldBe 3
      duplicates(0).related.head.start.line shouldBe 2
      duplicates(1).span.get.start.line shouldBe 3
      duplicates(1).related.head.start.line shouldBe 2
      results.last._2.map(_.code) shouldBe Vector("LEX_PRESENTATION_METADATA")
    }
    "distinguish invalid selector keys, ambiguous labels and preference failures" in {
      Given("source selectors with invalid language, ambiguous labels and dangling preferences")
      val template = "lexidox { presentation { version = 1, original = { collection = titles, language = en, text = Retry }, role = ordinary-term%s } }"
      val invalidlanguage = template.format(", canonical = [ { collection = titles, language = en_US, text = Retry } ]")
      val ambiguous = template.format("")
      val dangling = template.format(", preferences = [ { document_language = en, label = { collection = aliases, language = ja, text = Missing } } ]")
      val untagged = template.format(", canonical = [ { collection = aliases, language = ja, text = Untagged } ]")
      When("the selectors are bound to the exact emitted labels")
      val languageerrors = parse(_page, LexiDoxOrderedProperties.declarations(invalidlanguage).get, 1, "retry.dox")._2
      val ambiguouspage = _page.copy(titles = _page.titles :+ Label("Retry", Some("EN")))
      val ambiguityerrors = parse(ambiguouspage, LexiDoxOrderedProperties.declarations(ambiguous).get, 1, "retry.dox")._2
      val preferenceerrors = parse(_page, LexiDoxOrderedProperties.declarations(dangling).get, 1, "retry.dox")._2
      val untaggedpage = _page.copy(aliases = _page.aliases :+ Label("Untagged"))
      val untaggederrors = parse(untaggedpage, LexiDoxOrderedProperties.declarations(untagged).get, 1, "retry.dox")._2
      Then("each failure uses its declared diagnostic category")
      languageerrors.map(_.code) should contain ("LEX_PRESENTATION_METADATA")
      ambiguityerrors.map(_.code) should contain ("LEX_PRESENTATION_LABEL")
      preferenceerrors.map(_.code) should contain ("LEX_PRESENTATION_PREFERENCE")
      untaggederrors.map(_.code) should contain ("LEX_PRESENTATION_LABEL")
    }
    "reject duplicate canonical and document languages regardless of case" in {
      Given("case variants of the same complete tags in two ordered arrays")
      val source = """lexidox { presentation {
        |  version = 1
        |  original = { collection = titles, language = en, text = Retry }
        |  role = named-pattern
        |  canonical = [ { collection = titles, language = ja, text = 再試行 }, { collection = titles, language = JA, text = 再試行 } ]
        |  preferences = [ { document_language = en, label = { collection = titles, language = en, text = Retry } },
        |                  { document_language = EN, label = { collection = titles, language = en, text = Retry } } ]
        |} }""".stripMargin
      When("the declarations are bound")
      val diagnostics = parse(_page, LexiDoxOrderedProperties.declarations(source).get, 1, "retry.dox")._2
      Then("both later declarations point to their first declarations")
      val duplicates = diagnostics.filter(_.code == "LEX_PRESENTATION_DUPLICATE")
      duplicates.map(_.value) shouldBe Vector(Some("JA"), Some("EN"))
      duplicates.forall(_.related.size == 1) shouldBe true
      duplicates.map(_.span.get.start.line) shouldBe Vector(5, 7)
      duplicates.map(_.related.head.start.line) shouldBe Vector(5, 6)
    }
    "reject a selector that does not uniquely bind without removing the baseline page" in {
      Given("a selector for an unavailable title")
      val source = "lexidox { presentation { version = 1, original = { collection = titles, language = en, text = Missing }, role = ordinary-term } }"
      val declarations = LexiDoxOrderedProperties.declarations(source).get
      When("the source is validated against the emitted labels")
      val result = parse(_page, declarations, 1, "retry.dox")
      Then("the presentation is absent and the label error is separate")
      result._1 shouldBe None
      result._2.map(_.code) should contain ("LEX_PRESENTATION_LABEL")
      _page.titles.map(_.text) should contain ("Retry")
    }
  }

  "Presentation wire data" should {
    "round-trip typed selectors, unknown nested data and an unsupported extension" in {
      Given("a valid page with an optional extension and an authored reference")
      val page = _page.copy(presentation = Some(_presentation))
      val candidate = Candidate(page.space, page.termIri, page.conceptIri, page.pageIri)
      val envelope = Envelope(Vector(Space(page.space, page.spaceIri)), Vector(page),
        Vector(Reference("Retry", _span, AllSpaces, Resolved(candidate), Some("the retry pattern"))), Vector.empty)
      val json = LexiDoxWire.render(envelope)
      val nested = json.replace("\"collection\":\"titles\"", "\"extra\":true,\"collection\":\"titles\"")
      val unsupported = json.replace("\"presentation\":{\"version\":1", "\"presentation\":{\"version\":2")

      When("a producer reads and writes each wire document")
      val decoded = LexiDoxWire.read(nested).toOption.get
      val opaque = LexiDoxWire.read(unsupported).toOption.get

      Then("known fields bind, optional unknown fields survive, and unsupported data stays opaque")
      decoded.pages.head.presentation shouldBe Some(_presentation)
      decoded.references.head.visibleText shouldBe Some("the retry pattern")
      io.circe.parser.parse(LexiDoxWire.render(decoded)) shouldBe io.circe.parser.parse(nested)
      opaque.pages.head.presentation shouldBe None
      opaque.readDiagnostics.map(_.code) shouldBe Vector("LEX_PRESENTATION_VERSION")
      io.circe.parser.parse(LexiDoxWire.render(opaque)) shouldBe io.circe.parser.parse(unsupported)
    }
    "retain explicit empty arrays and resolve a reference with an empty fallback" in {
      Given("an extension with explicitly empty optional arrays and a resolved occurrence")
      val presentation = _presentation.copy(canonical = Vector.empty, preferences = Vector.empty,
        canonicalPresent = true, preferencesPresent = true)
      val definition = Section("standard", "DEFINITION", "DEFINITION", Content("Retry", "Retry"), _span)
      val page = _page.copy(sections = Vector(definition), presentation = Some(presentation))
      val config = Configuration(Vector(Space(page.space, page.spaceIri)), Vector.empty)
      val entry = LexiDoxProducer.Entry(page, _span)
      When("the producer resolves the occurrence and reads back its wire output")
      val envelope = LexiDoxProducer.produce(config, Vector(entry), Vector(ReferenceInput("Retry", _span, None, None)))
      val wire = LexiDoxWire.render(envelope)
      val decoded = LexiDoxWire.read(wire).toOption.get
      Then("the fallback is present even when empty and both arrays remain present")
      val candidate = Candidate(page.space, page.termIri, page.conceptIri, page.pageIri)
      envelope.references.head.resolution shouldBe Resolved(candidate)
      decoded.references.head.resolution shouldBe Resolved(candidate)
      envelope.references.head.visibleText shouldBe Some("")
      decoded.references.head.visibleText shouldBe Some("")
      val extension = io.circe.parser.parse(wire).toOption.get.hcursor.downField("pages").downN(0).downField("presentation")
      extension.get[Vector[io.circe.Json]]("canonical").toOption shouldBe Some(Vector.empty)
      extension.get[Vector[io.circe.Json]]("preferences").toOption shouldBe Some(Vector.empty)
    }
    "reject quoted versions and missing visible text on resolved presentation references" in {
      Given("a valid presentation and a resolved reference")
      val page = _page.copy(presentation = Some(_presentation))
      val candidate = Candidate(page.space, page.termIri, page.conceptIri, page.pageIri)
      val envelope = Envelope(Vector(Space(page.space, page.spaceIri)), Vector(page),
        Vector(Reference("Retry", _span, AllSpaces, Resolved(candidate), Some("shown"))), Vector.empty)
      val wire = LexiDoxWire.render(envelope)
      val quoted = wire.replace("\"presentation\":{\"version\":1", "\"presentation\":{\"version\":\"1\"")
      val missing = wire.replace(",\"visible_text\":\"shown\"", "")
      val missingversion = wire.replace("\"presentation\":{\"version\":1,", "\"presentation\":{")
      val nullversion = wire.replace("\"presentation\":{\"version\":1", "\"presentation\":{\"version\":null")
      When("the strict reader consumes each malformed document")
      Then("neither is accepted as a valid typed envelope")
      LexiDoxWire.read(quoted).isLeft shouldBe true
      LexiDoxWire.read(missingversion).isLeft shouldBe true
      LexiDoxWire.read(nullversion).isLeft shouldBe true
      LexiDoxWire.read(missing).isLeft shouldBe true
    }
    "reject empty presentation objects while retaining legacy opaque data" in {
      Given("a page carrying presentation data on the wire")
      val page = _page.copy(presentation = Some(_presentation))
      val wire = LexiDoxWire.render(Envelope(Vector(Space(page.space, page.spaceIri)), Vector(page), Vector.empty, Vector.empty))
      val json = io.circe.parser.parse(wire).toOption.get
      def _replace_(value: io.circe.Json): String = json.mapObject { root =>
        root.add("pages", root("pages").get.mapArray(_.map(_.mapObject(_.add("presentation", value)))))
      }.noSpaces
      val empty = _replace_(io.circe.Json.obj())
      val legacy = _replace_(io.circe.Json.obj("theme" -> io.circe.Json.fromString("classic")))
      When("the wire reader consumes each object")
      val decoded = LexiDoxWire.read(legacy).toOption.get
      Then("the empty object is malformed and the legacy object survives")
      LexiDoxWire.read(empty).isLeft shouldBe true
      decoded.pages.head.presentation shouldBe None
      io.circe.parser.parse(LexiDoxWire.render(decoded)) shouldBe io.circe.parser.parse(legacy)
    }
    "reject duplicate wire members before constructing an envelope" in {
      Given("a wire document with repeated envelope and nested extension names")
      val page = _page.copy(presentation = Some(_presentation))
      val json = LexiDoxWire.render(Envelope(Vector(Space(page.space, page.spaceIri)), Vector(page), Vector.empty, Vector.empty))
      val rootduplicate = json.replace("\"schema\":", "\"schema\":\"lexidox-knowledge/1\",\"schema\":")
      val nestedduplicate = json.replace("\"collection\":\"titles\"", "\"collection\":\"titles\",\"collection\":\"titles\"")

      When("the strict reader processes the documents")
      Then("both structural errors are rejected")
      LexiDoxWire.read(rootduplicate).isLeft shouldBe true
      LexiDoxWire.read(nestedduplicate).isLeft shouldBe true
    }
  }

}
