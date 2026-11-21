package org.smartdox.doxsite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import org.goldenport.realm.Realm
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox.generator.Context
import org.smartdox.parser.Dox2Parser

/*
 * @since   Oct.  1, 2026
 * @version Oct.  1, 2026
 */
class DoxSiteEffectiveSourceSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "DoxSite effective source" should {
    "physical relative includes" which {
      "resolve an ordinary page from its physical directory like the direct parser" in {
        Given("an ordinary page and a Document Project with distinct relative include content")
        val dir = _fixture()
        try {
          val context = Context.create()
          val sourcefile = dir.resolve("guide/ordinary.dox").toFile.getCanonicalFile
          val source = new String(Files.readAllBytes(sourcefile.toPath), StandardCharsets.UTF_8)
          val parserconfig = Dox2Parser.Config.default.copy(file = Some(sourcefile.toURI))

          When("the direct parser and DoxSite interpret the same ordinary source")
          val direct = Dox2Parser.parse(parserconfig, source)
          val site = DoxSite.create(context, dir.toFile, None,
            DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full))
          val effective = site.space.getNode("guide/ordinary.dox").
            flatMap(DoxSiteEffectiveContent.effectiveContent).get
          val realm = site.toRealm(context)
          implicit val i18ncontext = context.i18NContext
          val html = realm.getString("en/guide/ordinary.html").get

          Then("both interpretations retain the ordinary directory's included content")
          direct.toPlainText should include ("Ordinary physical include sentinel.")
          effective.getDox.toPlainText shouldBe direct.toPlainText
          effective.getDox.toPlainText should not include ("Project physical include sentinel.")
          And("the ordinary page retains its public route and renders the included text")
          effective.logicalPath.v shouldBe "guide/ordinary.dox"
          effective.sourcePath.v shouldBe "guide/ordinary.dox"
          html should include ("Ordinary physical include sentinel.")
        } finally {
          _delete(dir)
        }
      }

      "resolve a Document Project index from its physical package directory" in {
        Given("a Document Project index whose relative include differs from the guide directory's include")
        val dir = _fixture()
        try {
          val context = Context.create()

          When("DoxSite interprets the canonical package index and produces public pages")
          val site = DoxSite.create(context, dir.toFile, None,
            DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full))
          val effective = site.space.getNode("guide/project.dox").
            flatMap(DoxSiteEffectiveContent.effectiveContent).get
          val realm = site.toRealm(context)
          implicit val i18ncontext = context.i18NContext
          val html = realm.getString("en/guide/project.html").get

          Then("effective content retains the include resolved beside the physical index")
          effective.getDox.toPlainText should include ("Project physical include sentinel.")
          effective.getDox.toPlainText should not include ("Ordinary physical include sentinel.")
          And("the package exposes its logical document and public HTML route")
          effective.logicalPath.v shouldBe "guide/project.dox"
          effective.sourcePath.v shouldBe "guide/project.dox/index.dox"
          html should include ("Project physical include sentinel.")
          realm.getString("en/guide/project.dox/index.html") shouldBe None
          realm.getString("ja/guide/project.dox/index.html") shouldBe None
        } finally {
          _delete(dir)
        }
      }
    }

    "LexiDox output" should {
      "produce portable multiline references through physical and virtual sites" in {
        Given("the unchanged portable Space, reference, pattern and legacy fixtures")
        val dir = _fixture()
        try {
          val names = Vector("sales", "history", "reference", "pattern", "legacy")
          val input = Realm.create()
          names.foreach { name =>
            val path = s"spaces/$name.dox"
            val source = new String(Files.readAllBytes(Paths.get("src/test/resources/lexidox").resolve(path)), StandardCharsets.UTF_8)
            _write(dir.resolve(path), source)
            input.backend.setContent(path, Realm.StringData(source))
          }
          import org.smartdox.lexidox.LexiDoxModel._
          val settings = Configuration(
            Vector(Space("sales", "https://example.org/space/sales"), Space("history", "https://example.org/space/history")),
            Vector("sales", "history", "reference", "pattern").map(name =>
              SourceDocument(s"spaces/$name.dox", s"https://example.org/source/$name")))
          val config = DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full, lexidox = Some(settings))

          When("the normal physical directory and origin-less Realm are rendered")
          val context = Context.create()
          implicit val i18ncontext = context.i18NContext
          val outputs = Vector(DoxSite.create(context, dir.toFile, None, config).toRealm(context),
            DoxSite.create(context, input, None, config).toRealm(context))

          Then("both routes publish matching positions, bindings, graphs and compatible HTML")
          outputs.foreach { output =>
            val html = output.getString("en/spaces/reference.html").get
            html should include ("https://example.org/page/sales/work")
            html should include ("https://example.org/page/history/work")
            html should include ("未知")
            html should not include ("<lexiref")
            output.getString("en/spaces/legacy.html").get should include ("Existing content")
            output.getString("en/spaces/pattern.html").get should include ("backoff")
            val json = output.getString("metadata/lexidox/knowledge-v1.json").get
            val root = io.circe.parser.parse(json).toOption.get.hcursor
            val pages = root.get[Vector[io.circe.Json]]("pages").toOption.get
            val retryiri = "https://example.org/page/sales/retry"
            val retry = pages.find(_.hcursor.get[String]("page_iri").toOption.contains(retryiri)).get.hcursor
            val sections = retry.get[Vector[io.circe.Json]]("sections").toOption.get
            sections.map(_.hcursor.get[String]("original_heading").toOption.get) shouldBe Vector(
              "DEFINITION", "CONTEXT", "PROBLEM", "SOLUTION", "SOURCE", "REFERENCES",
              "SimpleModeling", "Implementation Notes")
            val diagnostics = root.get[Vector[io.circe.Json]]("diagnostics").toOption.get
            diagnostics.map { diagnostic =>
              val cursor = diagnostic.hcursor
              val span = cursor.downField("span")
              (cursor.get[String]("code").toOption.get, cursor.get[String]("severity").toOption.get,
                cursor.get[String]("value").toOption.get, span.get[String]("source").toOption.get,
                span.downField("start").get[Int]("line").toOption.get,
                span.downField("start").get[Int]("column").toOption.get,
                span.downField("end").get[Int]("line").toOption.get,
                span.downField("end").get[Int]("column").toOption.get)
            } shouldBe Vector(
              ("LEX_SECTION_RECOMMENDED", "warning", "CONSEQUENCES", "spaces/pattern.dox", 1, 1, 1, 6),
              ("LEX_REFERENCE_UNDEFINED", "error", "未知", "spaces/reference.dox", 12, 5, 12, 36))
            val refs = root.get[Vector[io.circe.Json]]("references").toOption.get
            refs.size shouldBe 3
            refs.map(_.hcursor.downField("span").downField("start").get[Int]("line").toOption.get) shouldBe Vector(10, 11, 12)
            refs.map(_.hcursor.downField("span").downField("start").get[Int]("column").toOption.get) shouldBe Vector(5, 5, 5)
            refs.map(_.hcursor.downField("span").downField("end").get[Int]("column").toOption.get) shouldBe Vector(36, 52, 36)
            json should include ("LEX_REFERENCE_UNDEFINED")
            json should include ("https://example.org/page/sales/work")
            json should include ("https://example.org/page/history/work")
            val ttl = output.getString("metadata/lexidox/knowledge-v1.ttl").get
            val jsonld = output.getString("metadata/lexidox/knowledge-v1.jsonld").get
            ttl should include ("https://example.org/concept/sales-work")
            jsonld should include ("https://example.org/concept/literary-work")
            val graph = io.circe.parser.parse(jsonld).toOption.get.asArray.get
            val predicate = "https://www.simplemodeling.org/lexidox/ontology/1#section"
            for (index <- 1 to sections.size) {
              val sectioniri = org.smartdox.lexidox.LexiDoxGraph.sectionIri(retryiri, index)
              ttl should include (s"<$retryiri> <$predicate> <$sectioniri> .")
              graph.exists { item =>
                val cursor = item.hcursor
                cursor.get[String]("@id").toOption.contains(retryiri) &&
                  cursor.downField(predicate).downN(0).get[String]("@id").toOption.contains(sectioniri)
              } shouldBe true
            }
          }
        } finally { _delete(dir) }
      }

      "produce presentation metadata from physical and virtual authored sources" in {
        Given("the portable Retry, invalid presentation, reference and legacy sources")
        val dir = _fixture()
        try {
          val input = Realm.create()
          val root = Paths.get("src/test/resources/lexidox/presentation-v1")
          Vector("retry", "invalid", "reference", "legacy").foreach { name =>
            val path = s"presentation/$name.dox"
            val source = new String(Files.readAllBytes(root.resolve(path)), StandardCharsets.UTF_8)
            _write(dir.resolve(path), source)
            input.backend.setContent(path, Realm.StringData(source))
          }
          import org.smartdox.lexidox.LexiDoxModel._
          val settings = Configuration(Vector(Space("software-architecture", "https://example.org/space/software-architecture")),
            Vector(SourceDocument("presentation/retry.dox", "https://example.org/source/retry"),
              SourceDocument("presentation/invalid.dox", "https://example.org/source/invalid")))
          val config = DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full, lexidox = Some(settings))
          val context = Context.create()
          implicit val i18ncontext = context.i18NContext

          When("both ordinary site routes render the same authored input")
          val outputs = Vector(DoxSite.create(context, dir.toFile, None, config).toRealm(context),
            DoxSite.create(context, input, None, config).toRealm(context))

          Then("the valid extension and authored visible text are emitted separately from source errors")
          outputs.foreach { output =>
            val json = output.getString("metadata/lexidox/knowledge-v1.json").get
            val root = io.circe.parser.parse(json).toOption.get.hcursor
            val pages = root.get[Vector[io.circe.Json]]("pages").toOption.get
            val retry = pages.find(_.hcursor.get[String]("page_iri").toOption.contains("https://example.org/page/retry")).get.hcursor
            output.getString("en/presentation/retry.html").get should include ("class=\"reference-section\"")
            retry.get[Vector[io.circe.Json]]("sections").toOption.get.map(
              _.hcursor.get[String]("original_heading").toOption.get) shouldBe
              Vector("DEFINITION", "CONTEXT", "PROBLEM", "SOLUTION", "CONSEQUENCES")
            retry.downField("presentation").get[Int]("version").toOption shouldBe Some(1)
            retry.downField("presentation").downField("original").get[String]("text").toOption shouldBe Some("Retry")
            val invalid = pages.find(_.hcursor.get[String]("page_iri").toOption.contains("https://example.org/page/backoff")).get.hcursor
            invalid.downField("presentation").focus shouldBe None
            val diagnostics = root.get[Vector[io.circe.Json]]("presentation_diagnostics").toOption.get
            diagnostics.map(_.hcursor.get[String]("code").toOption.get) should contain ("LEX_PRESENTATION_DUPLICATE")
            val refs = root.get[Vector[io.circe.Json]]("references").toOption.get
            refs.find(_.hcursor.get[String]("label").toOption.contains("Retry")).get.hcursor.get[String]("visible_text").toOption shouldBe Some("the retry pattern")
            output.getString("en/presentation/reference.html").get should include ("<em>retry</em>")
            output.getString("metadata/lexidox/knowledge-v1.ttl").get should include ("https://example.org/concept/retry")
            output.getString("metadata/lexidox/knowledge-v1.jsonld").get should include ("https://example.org/concept/retry")
            output.getString("en/presentation/legacy.html").get should include ("Existing content")
          }
        } finally { _delete(dir) }
      }

      "exclude references from an unsupported version" in {
        Given("a valid page and a reference-only source declaring version two")
        val dir = _fixture()
        try {
          val sales = new String(Files.readAllBytes(Paths.get("src/test/resources/lexidox/spaces/sales.dox")), StandardCharsets.UTF_8)
          val reference = "参照\n====\n\n# HEAD\n\nlexidox { version = 2, space = \"sales\" }\n\n# 本文\n\n<lexiref term=\"作品\">作品表示</lexiref>\n"
          _write(dir.resolve("sales.dox"), sales)
          _write(dir.resolve("reference.dox"), reference)
          val settings = org.smartdox.lexidox.LexiDoxModel.Configuration(
            Vector(org.smartdox.lexidox.LexiDoxModel.Space("sales", "https://example.org/space/sales")),
            Vector(org.smartdox.lexidox.LexiDoxModel.SourceDocument("sales.dox", "https://example.org/source/sales")))
          val context = Context.create()
          val config = DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full, lexidox = Some(settings))
          When("the ordinary site builder renders the source")
          val realm = DoxSite.create(context, dir.toFile, None, config).toRealm(context)
          implicit val i18ncontext = context.i18NContext
          val json = realm.getString("metadata/lexidox/knowledge-v1.json").get
          val html = realm.getString("en/reference.html").get
          Then("the version diagnostic remains, without a reference or link")
          json should include ("LEX_VERSION")
          io.circe.parser.parse(json).toOption.get.hcursor.get[Vector[io.circe.Json]]("references").toOption.get shouldBe empty
          html should include ("作品表示")
          html should not include ("href=\"https://example.org/page/sales/work\"")
        } finally { _delete(dir) }
      }

      "publish resolved references and leave failed references unlinked" in {
        Given("a portable LexiDox page and a source with one resolved and one undefined reference")
        val dir = _fixture()
        try {
          val sales = new String(Files.readAllBytes(Paths.get("src/test/resources/lexidox/spaces/sales.dox")), StandardCharsets.UTF_8)
          val reference = "参照\n====\n\n# HEAD\n\nlexidox { version = 1, space = \"sales\" }\n\n# 本文\n\n<lexiref term=\"作品\">作品表示</lexiref> と <lexiref term=\"未知\">未知表示</lexiref>。\n"
          _write(dir.resolve("sales.dox"), sales)
          _write(dir.resolve("reference.dox"), reference)
          val settings = org.smartdox.lexidox.LexiDoxModel.Configuration(
            Vector(org.smartdox.lexidox.LexiDoxModel.Space("sales", "https://example.org/space/sales")),
            Vector(org.smartdox.lexidox.LexiDoxModel.SourceDocument("sales.dox", "https://example.org/source/sales")))
          val context = Context.create()
          val config = DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full, lexidox = Some(settings))

          When("the normal site builder generates its realm")
          val site = DoxSite.create(context, dir.toFile, None, config)
          val realm = site.toRealm(context)
          implicit val i18ncontext = context.i18NContext
          val json = realm.getString("metadata/lexidox/knowledge-v1.json").get
          val turtle = realm.getString("metadata/lexidox/knowledge-v1.ttl").get
          val html = realm.getString("en/reference.html").get

          Then("the interchange, graph and rendered references use the same resolution")
          json should include ("https://example.org/page/sales/work")
          json should include ("LEX_REFERENCE_UNDEFINED")
          turtle should include ("https://example.org/concept/sales-work")
          html should include ("href=\"https://example.org/page/sales/work\"")
          html should include ("作品表示")
          html should include ("未知表示")
          html should not include ("<lexiref")
          import scala.collection.JavaConverters._
          org.jsoup.Jsoup.parse(html).select("a").asScala.exists(_.text().contains("未知表示")) shouldBe false
        } finally {
          _delete(dir)
        }
      }
    }

    "Document Project public input selection" which {
      "keep subordinate and review sources outside the public page candidates" in {
        Given("a canonical package index alongside subordinate Dox and private Dox and Markdown review sources")
        val dir = _fixture()
        try {
          val context = Context.create()

          When("DoxSite selects package pages and produces the public realm")
          val site = DoxSite.create(context, dir.toFile, None,
            DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full))
          val realm = site.toRealm(context)
          implicit val i18ncontext = context.i18NContext

          Then("only the canonical index contributes a public package document")
          site.space.getContent("guide/project.dox/index.dox") should not be empty
          site.space.getContent("guide/project.dox/parts/content.dox") shouldBe empty
          site.space.getContent("guide/project.dox/review/private.dox") shouldBe empty
          site.space.getContent("guide/project.dox/review/private.md") shouldBe empty
          And("subordinate and review sources receive no public HTML route in either locale")
          for {
            locale <- List("en", "ja")
            source <- List("parts/content", "review/private")
          } realm.getString(s"$locale/guide/project.dox/$source.html") shouldBe None
        } finally {
          _delete(dir)
        }
      }
    }
  }

  private def _fixture(): Path = {
    val parent = Files.createDirectories(Paths.get("target/phase75"))
    val dir = Files.createTempDirectory(parent, "effective-source-")
    _write(dir.resolve("guide/ordinary.dox"), "# Ordinary\n\ninclude::parts/content.dox[]\n")
    _write(dir.resolve("guide/parts/content.dox"), "Ordinary physical include sentinel.\n")
    _write(dir.resolve("guide/project.dox/index.dox"), "# Project\n\ninclude::parts/content.dox[]\n")
    _write(dir.resolve("guide/project.dox/parts/content.dox"), "Project physical include sentinel.\n")
    _write(dir.resolve("guide/project.dox/review/private.dox"), "Private Dox review sentinel.\n")
    _write(dir.resolve("guide/project.dox/review/private.md"), "# Private Markdown review\n\nPrivate Markdown review sentinel.\n")
    dir
  }

  private def _write(path: Path, content: String): Unit = {
    Option(path.getParent).foreach(Files.createDirectories(_))
    Files.write(path, content.getBytes(StandardCharsets.UTF_8))
  }

  private def _delete(path: Path): Unit = {
    val stream = Files.walk(path)
    try {
      import scala.collection.JavaConverters._
      stream.iterator.asScala.toVector.reverse.foreach(Files.deleteIfExists)
    } finally {
      stream.close()
    }
  }
}
