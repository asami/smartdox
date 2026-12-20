package org.smartdox.parser

import scalaz._, Scalaz._
import java.io.{ByteArrayOutputStream, PrintStream}
import java.util.Locale
import org.scalatest.GivenWhenThen
import org.scalatestplus.junit.JUnitRunner
import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import org.junit.runner.RunWith
import org.goldenport.i18n.I18NContext
import org.goldenport.scalatest.ScalazMatchers
import org.goldenport.parser.{LogicalLine, LogicalParagraph, ParseLocation}
import org.goldenport.tree.TreeTransformer
import org.smartdox.diagnostics.{RenderingDiagnosticStage, StructuredRenderingDiagnosticException}
import org.smartdox.references.NumberedReferenceIndex
import org.smartdox.transformers.LanguageFilterTransformer
import org.smartdox.{AppendixMarker, Dfn, Div, Document, Dox, Figure, Hyperlink, InlineMacro, NoTerm, NumberedReference, Program, ReferenceImg, Section, SectionLabelMarker, Span, Table, Term}

/*
 * @since   Oct. 14, 2018
 *  version Nov. 12, 2018
 *  version Dec. 31, 2018
 *  version Sep.  5, 2024
 *  version Aug. 16, 2025
 *  version Apr. 19, 2026
 *  version Jun. 23, 2026
 *  version Jul.  6, 2026
 *  version Aug. 24, 2026
 *  version Sep.  8, 2026
 *  version Oct.  1, 2026
 *  version Nov. 30, 2026
 * @version Dec. 21, 2026
 * @author  ASAMI, Tomoharu
 */
@RunWith(classOf[JUnitRunner])
class Dox2ParserSpec extends AnyWordSpec with Matchers with ScalazMatchers with GivenWhenThen with UseDox2Parser {
  "figure annotations" should {
    "retain a label with its caption in either annotation order" in {
      Given("captioned images with a label before or after the caption")
      val sources = Vector(
        "#+CAPTION: Flow\n#+LABEL: fig-flow\n[[image/flow.png]]",
        "#+LABEL: fig-flow\n#+CAPTION: Flow\n[[image/flow.png]]"
      )

      When("the SmartDox line parser reads each image")
      val figures = sources.map { source =>
        val parsed = Dox2Parser.parse("Title\n=====\n\n# Body\n\n" + source + "\n")
        _nodes(parsed).collectFirst { case m: Figure => m }.get
      }

      Then("both figures preserve the caption and target label")
      figures.foreach { figure =>
        figure.label shouldBe Some("fig-flow")
        figure.caption.toText shouldBe "Flow"
        figure.caption.location should not be empty
        figure.location should not be empty
      }
    }

    "preserve the source identity of a labeled target" in {
      Given("a named source containing a labeled captioned image")
      val source = "Title\n=====\n\n# Body\n\n#+CAPTION: Flow\n#+LABEL: fig-flow\n[[image/flow.png]]\n"

      When("the parser reads the named document")
      val parsed = Dox2Parser.parseWithFilename("source.dox", source)
      val figure = _nodes(parsed).collectFirst { case m: Figure => m }.get

      Then("the target and caption locations retain the source identity and lines")
      figure.location.flatMap(_.uri).map(_.toString) shouldBe Some("source.dox")
      figure.location.flatMap(_.line) should not be empty
      figure.caption.location.flatMap(_.uri).map(_.toString) shouldBe Some("source.dox")
    }

    "keep a label-only image as an ordinary image" in {
      Given("an image with a label but no caption")
      val source = "#+LABEL: fig-flow\n[[image/flow.png]]"

      When("the SmartDox line parser reads it")
      val parsed = Dox2Parser.parse("Title\n=====\n\n# Body\n\n" + source + "\n")

      Then("it does not create a numbered figure")
      _nodes(parsed).collect { case m: Figure => m } shouldBe empty
      val images = _nodes(parsed).collect { case m: ReferenceImg => m }
      images should not be empty
      images.head.getId.map(_.id) shouldBe Some("fig-flow")
    }
  }

  "table annotations" should {
    "retain the caption and label locations in either annotation order" in {
      Given("a captioned and labeled table")
      val sources = Vector(
        "#+CAPTION: Flow\n#+LABEL: tab-flow\n| Name |\n| --- |\n| Value |",
        "#+LABEL: tab-flow\n#+CAPTION: Flow\n| Name |\n| --- |\n| Value |"
      )

      When("the SmartDox line parser reads each table")
      val tables = sources.map { source =>
        val parsed = Dox2Parser.parse("Title\n=====\n\n# Body\n\n" + source + "\n")
        _nodes(parsed).collectFirst { case m: Table => m }.get
      }

      Then("the label and caption remain available with source locations")
      tables.foreach { table =>
        table.label shouldBe Some("tab-flow")
        table.caption.map(_.toText) shouldBe Some("Flow")
        table.location should not be empty
        table.caption.flatMap(_.location) should not be empty
      }
    }
  }

  "appendix annotations" should {
    "retain markers before the first section and after an ordinary section" in {
      Given("appendix annotations at the document start and after main-body content")
      val sources = Vector(
        "#+APPENDIX:\n#+LABEL: app-method\n* Method\n\nText.\n",
        "* Main\n\nText.\n\n#+APPENDIX:\n#+LABEL: app-method\n* Method\n\nText.\n"
      )

      When("the Org-mode document parser builds its logical section hierarchy")
      val nodes = sources.map(source => _nodes(Dox2Parser.parse(Dox2Parser.Config.orgmode, source)))

      Then("the appendix marker and section label precede the intended heading in document order")
      nodes.foreach { document =>
        val marker = document.indexWhere(_.isInstanceOf[AppendixMarker])
        val label = document.indexWhere(_.isInstanceOf[SectionLabelMarker])
        val heading = document.indexWhere {
          case m: Section => m.titleName == "Method"
          case _ => false
        }
        marker should be >= 0
        label should be > marker
        heading should be > label
        document(label).asInstanceOf[SectionLabelMarker].label shouldBe "app-method"
        document(marker).location should not be empty
        document.collectFirst { case m: Section if m.titleName == "Main" => m }.foreach { main =>
          _nodes(main).exists(_.isInstanceOf[AppendixMarker]) shouldBe false
        }
      }
    }
  }

  "numbered references in annotations" should {
    "retain authored columns in caption and title values" in {
      Given("caption and title annotations with whitespace and Japanese text before an unresolved reference")
      val lines = Vector("#+CAPTION:   前xref:[#missing]", "#+TITLE:  前xref:[#missing]")

      When("each annotation is parsed with its source location")
      val annotations = lines.map { line =>
        val input = LogicalLine(line, Some(ParseLocation(Some(new java.net.URI("source.dox")), Some(7), Some(1))))
        DoxLinesParser.AnnotationMark.get(DoxLinesParser.Config.smartdox, input).get
      }

      Then("the references retain the authored column and source")
      annotations.zip(lines).foreach { case (annotation, line) =>
        val content = annotation match {
          case m: DoxLinesParser.CaptionAnnotation => m.caption
          case m: DoxLinesParser.TitleAnnotation => List(m.title)
          case other => fail(s"Unexpected annotation: $other")
        }
        val reference = content.toVector.flatMap(_nodes).collectFirst { case m: NumberedReference => m }.get
        reference.location.flatMap(_.uri).map(_.toString) shouldBe Some("source.dox")
        reference.location.flatMap(_.line) shouldBe Some(7)
        reference.location.flatMap(_.offset) shouldBe Some(line.indexOf("xref:") + 1)
        val document = org.smartdox.Document(org.smartdox.Head(), org.smartdox.Body(List(org.smartdox.Paragraph(List(reference)))))
        val diagnostic = org.smartdox.references.NumberedReferenceIndex.build(document).swap.toOption.get.head
        diagnostic.code shouldBe "document.reference.undefined"
        diagnostic.column shouldBe Some(line.indexOf("xref:") + 1)
        diagnostic.terminal shouldBe true
      }
    }
  }

  "numbered references in table cells" should {
    "retain the reference and its source column" in {
      Given("a named document with Japanese text adjacent to a reference in a table cell")
      val source = "Title\n=====\n\n# Body\n\n| 前xref:[#fig]後 |\n"

      When("the document parser reads the table")
      val parsed = Dox2Parser.parseWithFilename("source.dox", source)
      val reference = _nodes(parsed).collectFirst { case m: NumberedReference => m }.get

      Then("the reference retains its target and authored position")
      reference.target shouldBe "#fig"
      reference.location.flatMap(_.uri).map(_.toString) shouldBe Some("source.dox")
      reference.location.flatMap(_.line) shouldBe Some(6)
      reference.location.flatMap(_.offset) shouldBe Some(4)
    }
  }

  "numbered references in source modes" should {
    "recognize Dox and explicitly Enhanced Markdown without changing pure Markdown" in {
      Given("the same reference in supported and pure Markdown source modes")
      val source = "# Body\n\n前xref:[#fig]後\n"

      When("each configured document parser reads the source")
      val dox = Dox2Parser.parse(Dox2Parser.Config.default, source)
      val enhanced = Dox2Parser.parseWithFilename(Dox2Parser.Config.enhancedMarkdown, "article.md", source)
      val pure = Dox2Parser.parseWithFilename(Dox2Parser.Config.pureMarkdown, "article.md", source)

      Then("only the Dox and explicitly enhanced paths create numbered nodes")
      _nodes(dox).collect { case m: NumberedReference => m.target } shouldBe Vector("#fig")
      _nodes(enhanced).collect { case m: NumberedReference => m.target } shouldBe Vector("#fig")
      _nodes(pure).collect { case m: NumberedReference => m } shouldBe empty
    }
  }

  "inline tag pipeline" should {
    "report the filename-aware active delimiter through the structured parse diagnostic" in {
      Given("a filename-aware SmartDox input with an unsupported unclosed tilde delimiter")
      val source = "~~~text"

      When("Dox2Parser reaches end of input while parsing the authored delimiter")
      val failure = intercept[StructuredRenderingDiagnosticException] {
        Dox2Parser.parseWithFilename("articles/diagnostic.dox", source)
      }

      Then("the generic parse diagnostic retains the active delimiter source facets without parser state")
      failure.diagnostic.code shouldBe "document.syntax.invalid"
      failure.diagnostic.stage shouldBe RenderingDiagnosticStage.Parse
      failure.diagnostic.sourceIdentity shouldBe Some("articles/diagnostic.dox")
      failure.diagnostic.line shouldBe Some(1)
      failure.diagnostic.column shouldBe Some(3)
      failure.diagnostic.tokenContext shouldBe Some("~text")
      failure.diagnostic.tokenContext.get.length should be <= 160
      failure.diagnostic.terminal shouldBe true
      failure.diagnostic.retryable shouldBe false
      failure.getMessage should not include "end_Result"
      failure.getMessage should not include "InlineState"
    }

    "retain a later active delimiter location and bounded context after a long prefix" in {
      Given("a filename-aware SmartDox input whose unsupported delimiter follows a long authored prefix")
      val prefix = "x" * 200
      val source = s"$prefix~~~text"

      When("Dox2Parser reaches end of input while parsing the final authored tilde delimiter")
      val failure = intercept[StructuredRenderingDiagnosticException] {
        Dox2Parser.parseWithFilename("articles/diagnostic.dox", source)
      }

      Then("the syntax diagnostic starts its context at that delimiter rather than at input start")
      failure.diagnostic.code shouldBe "document.syntax.invalid"
      failure.diagnostic.sourceIdentity shouldBe Some("articles/diagnostic.dox")
      failure.diagnostic.line shouldBe Some(1)
      failure.diagnostic.column shouldBe Some(203)
      failure.diagnostic.tokenContext shouldBe Some("~text")
      failure.diagnostic.tokenContext.get.length should be <= 160
    }

    "retain a link after colon-terminated text inside a language span" in {
      Given("an English span with a colon and a space before an authored link, and a compact site macro")
      val source = "Title\n=====\n\n# Body\n\n<span lang=\"en\">Extension plans: [[https://example.org/ref][Guide]]</span>\n\nsite:[overview.dox]\n"

      When("the SmartDox parser interprets the document")
      val document = Dox2Parser.parse(Dox2Parser.Config.smartdox, source)
      val nodes = _nodes(document)

      Then("the span retains its text and link, and the compact site macro remains a site link")
      val span = nodes.collectFirst { case m: Span => m }.get
      span.attribute("lang") shouldBe Some("en")
      span.contents.head shouldBe org.smartdox.Text("Extension plans: ")
      val links = _nodes(span).collect { case m: Hyperlink => m }
      links should have size 1
      links.head.href.toString shouldBe "https://example.org/ref"
      links.head.contents.map(_.toText).mkString shouldBe "Guide"
      val sites = nodes.collect { case m: Hyperlink if m.isSite => m }
      sites should have size 1
      sites.head.href.toString shouldBe "overview.dox"
    }

    "defer attributed generic and RDF tags to DoxInlineParser" in {
      Given("a SmartDox document containing generic and RDF inline tags")
      val source =
        """Pipeline
          |========
          |
          |# Terms
          |
          |<span lang="ja">日本語</span>
          |<dfn about="https://example.com/term/entity" id="entity-anchor">Entity</dfn>
          |<term ref="https://example.com/term/entity" form="canonical">Entity</term>
          |""".stripMargin

      When("Dox2Parser parses the document through its SmartDox configuration")
      val document = Dox2Parser.parse(Dox2Parser.Config.smartdox, source).asInstanceOf[Document]
      val nodes = _nodes(document)

      Then("the inline parser retains each tag and its attributes")
      val span = nodes.collectFirst { case m: Span => m }.get
      val definition = nodes.collectFirst { case m: Dfn => m }.get
      val term = nodes.collectFirst { case m: Term => m }.get
      span.attribute("lang") shouldBe Some("ja")
      definition.attribute("about") shouldBe Some("https://example.com/term/entity")
      definition.attribute("id") shouldBe Some("entity-anchor")
      term.attribute("ref") shouldBe Some("https://example.com/term/entity")
      term.attribute("form") shouldBe Some("canonical")
    }

    "attach a supplied logical-line location to common and RDF tags" in {
      Given("a logical paragraph with an explicit source location and common plus RDF tags")
      val location = ParseLocation.create(42)
      val paragraph = LogicalParagraph(
        "<span lang=\"ja\">日本語</span><dfn about=\"https://example.com/term/entity\">Entity</dfn><term ref=\"https://example.com/term/entity\">Entity</term><noterm>literal</noterm>",
        location
      )

      When("Dox2Parser parses the logical paragraph through its SmartDox configuration")
      val document = Dox2Parser.parse(Dox2Parser.Config.smartdox, paragraph).asInstanceOf[Document]
      val nodes = _nodes(document)
      val span = nodes.collectFirst { case m: Span => m }.get
      val definition = nodes.collectFirst { case m: Dfn => m }.get
      val term = nodes.collectFirst { case m: Term => m }.get
      val noterm = nodes.collectFirst { case m: NoTerm => m }.get

      Then("every parsed tag retains the supplied logical-line location without changing its kind")
      span.location shouldBe Some(location)
      definition.location shouldBe Some(location)
      term.location shouldBe Some(location)
      noterm.location shouldBe Some(location)
    }

    "preserve generic boolean and self-closing tags with logical-line locations" in {
      Given("a source-located paragraph containing generic boolean and self-closing spans")
      val location = ParseLocation.create(48)
      val paragraphs = Vector(
        LogicalParagraph("<span enabled>text</span>", location),
        LogicalParagraph("<span/>", location),
        LogicalParagraph("<span enabled/>", location)
      )

      When("Dox2Parser parses each paragraph through its SmartDox configuration")
      val parsed = paragraphs.map { paragraph =>
        val document = Dox2Parser.parse(Dox2Parser.Config.smartdox, paragraph).asInstanceOf[Document]
        _nodes(document).collect { case m: Span => m }
      }

      Then("each supported span retains its attributes, empty contents, and source location")
      parsed should have size 3
      parsed.foreach { spans => spans should have size 1 }
      val spans = parsed.map(_.head)
      spans(0).attributes.list shouldBe List("enabled" -> "")
      spans(0).contents shouldBe List(org.smartdox.Text("text"))
      spans(1).attributes.list shouldBe Nil
      spans(1).contents shouldBe Nil
      spans(2).attributes.list shouldBe List("enabled" -> "")
      spans(2).contents shouldBe Nil
      spans.foreach(_.location shouldBe Some(location))
    }

    "select captioned images and resolve their references for each locale" in {
      Given("Japanese and English image spans with separate captions, labels, and references")
      val source =
        """#+CAPTION: 予約処理
          |#+LABEL: booking-ja
          |<span lang="ja">[[images/booking-ja.png]]</span>
          |
          |#+CAPTION: Booking
          |#+LABEL: booking-en
          |<span lang="en">[[images/booking-en.png]]</span>
          |
          |<span lang="ja">xref:[#booking-ja]</span>
          |
          |<span lang="en">xref:[#booking-en]</span>
          |""".stripMargin
      val variants = List((Locale.JAPANESE, "予約処理"), (Locale.ENGLISH, "Booking"))

      When("the parsed document is filtered and indexed for each locale")
      val document = Dox2Parser.parse(Dox2Parser.Config.smartdox, source).asInstanceOf[Document]
      val selections = variants.map { case (locale, caption) =>
        val context = TreeTransformer.Context.default[Dox].withI18NContext(I18NContext.default.withLocale(locale))
        val selected = Dox.transformDocument(document, LanguageFilterTransformer._strict(context))
        (locale.getLanguage, caption, selected, NumberedReferenceIndex.build(selected))
      }

      Then("only the selected figure remains and its label resolves to figure one")
      selections.foreach { case (language, caption, selected, result) =>
        val label = s"booking-$language"
        val figures = _nodes(selected).collect { case figure: Figure => figure }
        figures.map(_.attribute("lang")) shouldBe List(Some(language))
        figures.map(_.label) shouldBe List(Some(label))
        figures.map(_.img.src.toString) shouldBe List(s"images/$label.png")
        figures.map(_.caption.toPlainText) shouldBe List(caption)
        result.isRight shouldBe true
        val index = result.toOption.get
        index.references.map(_.target.label) shouldBe Vector(Some(label))
        index.target(label).map(_.number) shouldBe Some("1")
      }
    }

    "group a multiline generic div with its inline and image contents" in {
      Given("a SmartDox document whose generic div has a quoted URL and closes on its own physical line")
      val source =
        """<div lang="ja" href="https://example.com/modeling/path">
          |<span>日本語</span>
          |[[images/model.png]]
          |</div>
          |""".stripMargin

      When("Dox2Parser reads the document through goldenport logical-line grouping")
      val document = Dox2Parser.parse(Dox2Parser.Config.smartdox, source).asInstanceOf[Document]
      val div = _nodes(document).collectFirst { case m: Div => m }.get

      Then("the paired div retains its language, inline span, and image reference")
      div.attribute("lang") shouldBe Some("ja")
      div.attribute("href") shouldBe Some("https://example.com/modeling/path")
      _nodes(div).collectFirst { case m: Span => m }.get.contents shouldBe List(org.smartdox.Text("日本語"))
      _nodes(div).collectFirst { case m: ReferenceImg => m }.get.src.toString shouldBe "images/model.png"
    }

    "attach a supplied logical-line location to site and generic inline macros" in {
      Given("source-located site and generic inline macro inputs")
      val location = ParseLocation.create(47)
      val siteinput = LogicalLine("site:[overview.dox]", location)
      val genericinput = LogicalLine("prefix generic:[opaque]", location)

      When("DoxInlineParser parses both inputs through its SmartDox configuration")
      val site = DoxInlineParser.parse(
        DoxInlineParser.Config.smartdox.withLocation(siteinput.location),
        siteinput.text
      ).asInstanceOf[Hyperlink]
      val generic = _nodes(DoxInlineParser.parse(
        DoxInlineParser.Config.smartdox.withLocation(genericinput.location),
        genericinput.text
      )).collectFirst { case m: InlineMacro => m }.get

      Then("both concrete macro results retain the supplied location and original payload")
      site.location shouldBe Some(location)
      site.href.toString shouldBe "overview.dox"
      site.contents.map(_.toText).mkString shouldBe "overview.dox"
      generic.location shouldBe Some(location)
      generic.name shouldBe "generic"
      generic.contents shouldBe "opaque"
    }

    "retain logical-line locations across table list quote annotation and image paths" in {
      Given("source-located inputs for every DoxLines inline entry path")
      val tablelocation = ParseLocation.create(51)
      val listlocation = ParseLocation.create(52)
      val quotelocation = ParseLocation.create(53)
      val annotationlocation = ParseLocation.create(54)
      val imagelocation = ParseLocation.create(55)

      When("DoxLinesParser parses each paragraph through its SmartDox configuration")
      val table = DoxLinesParser.parse(
        DoxLinesParser.Config.smartdox,
        LogicalParagraph("| <span lang=\"ja\">表</span> |", tablelocation)
      )
      val list = DoxLinesParser.parse(
        DoxLinesParser.Config.smartdox,
        LogicalParagraph("- <term ref=\"https://example.com/term/list\">List</term>", listlocation)
      )
      val quote = DoxLinesParser.parse(
        DoxLinesParser.Config.smartdox,
        LogicalParagraph("> <dfn about=\"https://example.com/term/quote\">Quote</dfn>", quotelocation)
      )
      val annotation = DoxLinesParser.AnnotationMark.get(
        DoxLinesParser.Config.smartdox,
        LogicalLine("#+TITLE: <span lang=\"ja\">題名</span>", annotationlocation)
      ).collect {
        case DoxLinesParser.TitleAnnotation(title, _) => title
      }.get
      val image = DoxLinesParser.parse(
        DoxLinesParser.Config.smartdox,
        LogicalParagraph("[[image/location.png]]", imagelocation)
      )

      Then("the parsed tags retain their originating logical-line locations")
      _nodes(table).collectFirst { case m: Span => m }.get.location shouldBe Some(tablelocation)
      _nodes(list).collectFirst { case m: Term => m }.get.location shouldBe Some(listlocation)
      _nodes(quote).collectFirst { case m: Dfn => m }.get.location shouldBe Some(quotelocation)
      _nodes(annotation).collectFirst { case m: Span => m }.get.location shouldBe Some(annotationlocation)
      _nodes(image).collectFirst { case m: ReferenceImg => m }.get.location shouldBe Some(imagelocation)
    }
  }

  "HEAD section" should {
    "normalize SmartDox HEAD key-value shorthand into HOCON metadata" in {
      Given("a SmartDox document whose HEAD contains unquoted key-value metadata")
      When("Dox2Parser parses the SmartDox document")
      val dox = parse_dox("""業務報告
===

# HEAD

published_at=2026-06-02
organization=知識基盤開発室
author=山田 太郎

# 本文

本文です。
""").asInstanceOf[Document]
      val meta = dox.head.metadata
      Then("the metadata values are available in the requested locale")
      meta.getPublishedString(java.util.Locale.JAPANESE) should be (Some("2026-06-02"))
      meta.getOrganizationString(java.util.Locale.JAPANESE) should be (Some("知識基盤開発室"))
      meta.getAuthorString(java.util.Locale.JAPANESE) should be (Some("山田 太郎"))
    }

    "keep regular HOCON metadata support beside the shorthand" in {
      Given("a SmartDox document whose HEAD contains quoted HOCON metadata")
      When("Dox2Parser parses the SmartDox document")
      val dox = parse_dox("""業務報告
===

# HEAD

published_at="2026-06-02"
organization="知識基盤開発室"
author="山田 太郎"

# 本文

本文です。
""").asInstanceOf[Document]
      val meta = dox.head.metadata
      Then("the metadata values are preserved beside the shorthand form")
      meta.getPublishedString(java.util.Locale.JAPANESE) should be (Some("2026-06-02"))
      meta.getOrganizationString(java.util.Locale.JAPANESE) should be (Some("知識基盤開発室"))
      meta.getAuthorString(java.util.Locale.JAPANESE) should be (Some("山田 太郎"))
    }

    "parse only the leading metadata paragraph and keep descriptive child sections" in {
      Given("a HEAD section with a leading metadata paragraph and descriptive children")
      val stderr = new ByteArrayOutputStream()
      When("Dox2Parser parses the SmartDox document")
      val dox = Console.withErr(new PrintStream(stderr, true, "UTF-8")) {
        parse_dox("""業務報告
===

# HEAD

status=work-in-progress
published_at=2026-06-08

## SUMMARY

日本語の概要です。

## LEAD

詳しい導入文です。

# 本文

本文です。
""").asInstanceOf[Document]
      }
      val meta = dox.head.metadata
      Then("only the leading paragraph becomes metadata and child sections remain content")
      stderr.toString("UTF-8") should not include ("SmartDox HEAD metadata parse error:")
      meta.getPublishedString(java.util.Locale.JAPANESE) should be (Some("2026-06-08"))
      meta.getEffectiveSummaryString(java.util.Locale.JAPANESE) should be (Some("日本語の概要です。"))
      dox.toString should include ("本文です。")
    }

    "parse SmartDox HEAD metadata inside explicit Enhanced Markdown documents" in {
      Given("an explicit Enhanced Markdown document with a SmartDox HEAD metadata section")
      val stderr = new ByteArrayOutputStream()
      When("Dox2Parser parses the document using its Markdown filename")
      val dox = Console.withErr(new PrintStream(stderr, true, "UTF-8")) {
        Dox2Parser.parseWithFilename(Dox2Parser.Config.enhancedMarkdown, "published.md", """# HEAD

status=published
published_at=2026-06-23
author=山田 太郎

## SUMMARY

Markdown summary from SmartDox metadata section.

# Body

Markdown body.
""").asInstanceOf[Document]
      }
      val meta = dox.head.metadata
      Then("metadata is interpreted while the body remains Markdown content")
      stderr.toString("UTF-8") should not include ("SmartDox HEAD metadata parse error:")
      meta.status should be (org.smartdox.metadata.DocumentMetaData.Status.Published)
      meta.getPublishedString(java.util.Locale.ENGLISH) should be (Some("2026-06-23"))
      meta.getAuthorString(java.util.Locale.JAPANESE) should be (Some("山田 太郎"))
      meta.getEffectiveSummaryString(java.util.Locale.ENGLISH) should be (Some("Markdown summary from SmartDox metadata section."))
      dox.toString should include ("Markdown body.")
      dox.toString should not include ("status=published")
    }

    "parse leading metadata paragraph through filename based SmartDox parsing" in {
      Given("a filename-addressed SmartDox document with leading HEAD metadata")
      val stderr = new ByteArrayOutputStream()
      When("Dox2Parser parses the document using its SmartDox filename")
      val dox = Console.withErr(new PrintStream(stderr, true, "UTF-8")) {
        Dox2Parser.parseWithFilename("published.dox", """Published Article
=================

# HEAD

status=published
published_at=2026-06-08
title_image="https://example.com/image.jpg?q=80&w=1200"

## SUMMARY

Published summary.

# Body

Published body.
""").asInstanceOf[Document]
      }
      val meta = dox.head.metadata
      Then("publication metadata and body content are both retained")
      stderr.toString("UTF-8") should not include ("SmartDox HEAD metadata parse error:")
      meta.status should be (org.smartdox.metadata.DocumentMetaData.Status.Published)
      meta.getPublishedString(java.util.Locale.ENGLISH) should be (Some("2026-06-08"))
      meta.titleImage.map(_.toString) should be (Some("https://example.com/image.jpg?q=80&w=1200"))
      meta.getEffectiveSummaryString(java.util.Locale.ENGLISH) should be (Some("Published summary."))
      dox.toString should include ("Published body.")
    }

    "parse YAML front matter through filename based Markdown parsing" in {
      Given("a filename-addressed Markdown document with published YAML front matter")
      val source =
        """---
          |title: YAML Published Article
          |status: published
          |published_at: 2026-06-24
          |---
          |# Markdown Body
          |
          |Markdown body is preserved.
          |""".stripMargin

      When("Dox2Parser parses the Markdown document using its filename")
      val document = Dox2Parser.parseWithFilename("articles/yaml-published.md", source).asInstanceOf[Document]
      val metadata = document.head.metadata

      Then("the YAML metadata is normalized and the Markdown body remains document content")
      metadata.getTitleStringDefault shouldBe Some("YAML Published Article")
      metadata.status shouldBe org.smartdox.metadata.DocumentMetaData.Status.Published
      metadata.getPublishedString(java.util.Locale.ENGLISH) shouldBe Some("2026-06-24")
      document.toString should include ("Markdown body is preserved.")
    }

    "parse published fenced Scala source with quoted scala-cli directives" in {
      Given("a published SmartDox document containing a fenced Scala script with quoted directives")
      val source =
        """Scala CLI Script
          |================
          |
          |# HEAD
          |
          |status=published
          |published_at=2026-08-25
          |
          |# Body
          |
          |```scala
          |#!/usr/bin/env -S scala-cli shebang
          |//> using repository "https://repo.example/repository"
          |//> using dep "org.example:library:1.0.0"
          |
          |val message = "quoted Scala string"
          |```
          |""".stripMargin

      When("Dox2Parser parses the published document by filename")
      val document = Dox2Parser.parseWithFilename("published.dox", source).asInstanceOf[Document]
      val program = _nodes(document).collectFirst { case m: Program => m }.get

      Then("publication metadata and representative directive and source text are retained")
      document.head.metadata.status shouldBe org.smartdox.metadata.DocumentMetaData.Status.Published
      program.contents should include ("//> using repository \"https://repo.example/repository\"")
      program.contents should include ("//> using dep \"org.example:library:1.0.0\"")
      program.contents should include ("val message = \"quoted Scala string\"")
    }

    "report explicit HEAD metadata parse errors" in {
      Given("a SmartDox HEAD section containing malformed metadata")
      val stderr = new ByteArrayOutputStream()
      When("Dox2Parser parses the malformed document")
      val dox = Console.withErr(new PrintStream(stderr, true, "UTF-8")) {
        parse_dox("""業務報告
===

# HEAD

{

# 本文

本文です。
""").asInstanceOf[Document]
      }
      val message = "SmartDox HEAD metadata parse error:"
      Then("the parser exposes the diagnostic while retaining body content")
      stderr.toString("UTF-8") should include (message)
      dox.toString should include (message)
      dox.toString should include ("本文です。")
    }

    "leave malformed metadata-looking text as body when HEAD is absent" in {
      Given("a SmartDox document without a HEAD section that contains malformed metadata-looking text")
      When("Dox2Parser parses the document")
      val dox = parse_dox("""業務報告
===

{

本文です。
""").asInstanceOf[Document]
      Then("the text remains body content and does not become metadata")
      dox.head.metadata.getPublishedString(java.util.Locale.JAPANESE) should be (None)
      dox.toString should include ("{")
      dox.toString should include ("本文です。")
    }
  }

  "list parsing" should {
    "unordered lists" which {
      "typical 2" in {
        Given("a flat unordered SmartDox list")
        val source = "- One\n- Two\n"
        val expected = """<!DOCTYPE html><html><head/><body><ul><li>One</li><li>Two</li></ul></body></html>"""

        When("Dox2Parser renders the list")
        val rendered = Dox2Parser.parse(source).toString

        Then("the resulting list structure matches the established behavior")
        rendered shouldBe expected
      }
      "continue" in {
        Given("an unordered list item continued on an indented line")
        val source = "- This is \n a pen.\n"
        val expected = """<!DOCTYPE html><html><head/><body><ul><li>This is a pen.</li></ul></body></html>"""

        When("Dox2Parser renders the continued item")
        val rendered = Dox2Parser.parse(source).toString

        Then("the continuation remains part of that list item")
        rendered shouldBe expected
      }
      "continue 2" in {
        Given("a nested unordered list with continued content")
        val source = "- One\n - Two\n Two-One\n"
        val expected = """<!DOCTYPE html><html><head/><body><ul><li>One<ul><li>Two Two-One</li></ul></li></ul></body></html>"""

        When("Dox2Parser renders the nested list")
        val rendered = Dox2Parser.parse(source).toString

        Then("the nested item keeps its continued text")
        rendered shouldBe expected
      }
      "continue 2 xx" in {
        Given("paragraphs surrounding a nested unordered list")
        val source = "abc\n\n- One\n - Two\n - Three\n\nxyz"
        val expected = """<!DOCTYPE html><html><head/><body><p>abc</p><ul><li>One<ul><li>Two</li><li>Three</li></ul></li></ul><p>xyz</p></body></html>"""

        When("Dox2Parser renders the document")
        val rendered = Dox2Parser.parse(source).toString

        Then("paragraph and list boundaries remain unchanged")
        rendered shouldBe expected
      }
      "continue 2 x" in {
        Given("a nested unordered list with two child items")
        val source = "- One\n - Two\n - Three\n"
        val expected = """<!DOCTYPE html><html><head/><body><ul><li>One<ul><li>Two</li><li>Three</li></ul></li></ul></body></html>"""

        When("Dox2Parser renders the list")
        val rendered = Dox2Parser.parse(source).toString

        Then("the child items remain grouped beneath their parent")
        rendered shouldBe expected
      }
    }
//     "structure" which {
//       "empty" in {
//         parse_orgmode("",
//             "<!DOCTYPE html><html><head/><body/></html>")
//       }
//       "simple in top" in {
//         parse_orgmode("Hello SmartDox",
//             "<!DOCTYPE html><html><head/><body><p>Hello SmartDox</p></body></html>")
//       }
//       "multi line in top" in {
//         parse_orgmode("Hello\nSmartDox\n",
//             "<!DOCTYPE html><html><head/><body><p>Hello SmartDox</p></body></html>")
//       }
//       "auto title" in { FUTURE
//         parse_orgmode_auto_title("Hello SmartDox",
//             "<!DOCTYPE html><html><head><title>Hello SmartDox</title></head><body/></html>")
//       }
//       "auto title and body" in { FUTURE
//         // "Hello\nSmartDox\n"の場合の動きがorg-modeと異なるが、仕様としておく。
//         parse_orgmode_auto_title("Hello\n\nSmartDox\n",
//             "<!DOCTYPE html><html><head><title>Hello</title></head><body><p>SmartDox</p></body></html>")
//       }
//     }
//     "hyperlink" which {
//       "typical" in {
//         parse_orgmode("[[http://www.yahoo.com/][Yahoo]]",
//             """<!DOCTYPE html><html><head/><body><p><a href="http://www.yahoo.com/">Yahoo</a></p></body></html>""")
//       }
//       "simple" in {
//         parse_orgmode("[[http://www.yahoo.com/]]",
//             """<!DOCTYPE html><html><head/><body><p><a href="http://www.yahoo.com/">http://www.yahoo.com/</a></p></body></html>""")
//       }
//       "xml" in {
//         parse_orgmode("""<a href="http://www.yahoo.com/">Yahoo</a>""",
//             """<!DOCTYPE html><html><head/><body><p><a href="http://www.yahoo.com/">Yahoo</a></p></body></html>""")
//       }
//       "not hyperlink" in {
//         parse_orgmode("""[not link]""",
//             """<!DOCTYPE html><html><head/><body><p>[not link]</p></body></html>""")
//       }
//       "implicit hyperlink" in {
//         parse_orgmode("""http://www.yahoo.com/""",
//             """<!DOCTYPE html><html><head/><body><p><a href="http://www.yahoo.com/">http://www.yahoo.com/</a></p></body></html>""")
//       }
//     }
  }
  "Table" should {
    "table" which {
      val tabletypical = """|------
| one | two | three |
|----"""
      val tablesimple = """| one | two | three |"""
      val tablesimple2 = """| one | two | three """
      val tablemulti = """|------
| one | two | three |
| four | five | six |        
|----"""
      val tableheadertypical = """|-----
|h1|h2|h3|
|----
|one | two |three |
|four| five | six|
|---"""
      val tableheadersimple = """|h1|h2|h3|
|----
|one | two |three |
|four| five | six|"""
      val tablefootertypical = """|-----
|h1|h2|h3|
|----
|one | two |three |
|four| five | six|
|---
| sum1 |sum2 | sum3|
|---"""
      val tablefootersimple = """|h1|h2|h3|
|----
|one | two |three |
|four| five | six|
|---
| sum1 |sum2 | sum3|"""
      val tablecaption = """#+CAPTION: Title
#+LABEL: tablelabel
#+ATTR_HTML: width=80%
#+ATTR_LATEX: width=15cm
|-----
|h1|h2|h3|
|----
|one | two |three |
|four| five | six|
|---
| sum1 |sum2 | sum3|
|---"""
      val result = "<table><tbody><tr><td>one</td><td>two</td><td>three</td></tr></tbody></table>"
      val resultmulti = "<table><tbody><tr><td>one</td><td>two</td><td>three</td></tr><tr><td>four</td><td>five</td><td>six</td></tr></tbody></table>"
      val resultheader = "<table><thead><tr><th>h1</th><th>h2</th><th>h3</th></tr></thead><tbody><tr><td>one</td><td>two</td><td>three</td></tr><tr><td>four</td><td>five</td><td>six</td></tr></tbody></table>"
      val resultfooter = "<table><thead><tr><th>h1</th><th>h2</th><th>h3</th></tr></thead><tbody><tr><td>one</td><td>two</td><td>three</td></tr><tr><td>four</td><td>five</td><td>six</td></tr></tbody><tfoot><tr><td>sum1</td><td>sum2</td><td>sum3</td></tr></tfoot></table>"
      val resultcaption = """<table id="tablelabel"><caption>Title</caption><thead><tr><th>h1</th><th>h2</th><th>h3</th></tr></thead><tbody><tr><td>one</td><td>two</td><td>three</td></tr><tr><td>four</td><td>five</td><td>six</td></tr></tbody><tfoot><tr><td>sum1</td><td>sum2</td><td>sum3</td></tr></tfoot></table>"""
      // "typical" in {
      //   parse_orgmode_simple(tabletypical, result)
      // }
      // "simple" in {
      //   parse_orgmode_simple(tablesimple, result)
      // }
      // "simple2" in {
      //   parse_orgmode_simple(tablesimple2, result)
      // }
      // "multi" in {
      //   parse_orgmode_simple(tablemulti, resultmulti)
      // }
      // "header" in {
      //   parse_orgmode_simple(tableheadertypical, resultheader)
      // }
      // "headersimple" in {
      //   parse_orgmode_simple(tableheadersimple, resultheader)
      // }
      // "footer" in {
      //   parse_orgmode_simple(tablefootertypical, resultfooter)
      // }
      // "footersimple" in {
      //   parse_orgmode_simple(tablefootersimple, resultfooter)
      // }
      // "caption" in {
      //   parse_orgmode_simple(tablecaption, resultcaption)
      // }
//       "missing closing / and ] in table" in { future
//         parse_orgmode_simple("""| [[http://example.com/][Some/None] |""",
//             """<table><tbody><tr><td><a href="http://example.com/">Some/None</a></td></tr></tbody></table>""")
//       }
//       "external csv" in { future
//         parse_orgmode_simple("#+table: \"test.csv\" src\n",
//                              """<ttable uri="test.csv" src="true"/>""")
//       }
    }
  }
  val imgdot = "#+begin_dot image/simple.png\nDOT\n#+end_dot\n"
  "Image" should {
    "img" which {
      // "typical" in {
      //   parse_orgmode_simple("[[image/simple.png]]", """<p><img src="image/simple.png"/></p>""")
      // }
//       "embedded dot" in { future
//         parse_orgmode_simple(imgdot, """<p><img src="image/simple.png"/></p>""")
//       }
//       "embedded ditaa" in { future
//         parse_orgmode_simple("#+begin_ditaa image/simple.png\nDITAA\n#+end_ditaa\n", """<p><img src="image/simple.png"/></p>""")
//       }
//       "first,contents/second,contents" in { future
//         parse_orgmode_simple("* First\n1st contents.\n#+begin_dot image/simple.png\nDOT\n#+end_dot\n1st cont.\n** Second\n2nd *contents*.\n\ncont.\n* Next First\none\n\ntwo\n",
//             """<section><h2>First</h2><p>1st contents.<img src="image/simple.png"/>1st cont.</p><section><h3>Second</h3><p>2nd <b>contents</b>.</p><p>cont.</p></section></section><section><h2>Next First</h2><p>one</p><p>two</p></section>""")
//       }
    }
//     "figure" which {
//       val figure = """#+CAPTION: Figure
// #+LABEL: fig
// [[image/simple.png]]"""
//       val result = """<figure id="fig"><img src="image/simple.png"/><figcaption>Figure</figcaption></figure>"""
//       "typical" in {
//         parse_orgmode_simple(figure, result)
//       }
//       val figuredot = """#+CAPTION: Figure
// #+LABEL: fig
// """ + imgdot
//       "typical dot" in {
//         parse_orgmode_simple(figuredot, result)
//       }
//       "first,contents/second,contents" in {
//         parse_orgmode_simple("* First\n1st contents.\n#+CAPTION: Figure\n#+LABEL: fig\n#+begin_dot image/simple.png\nDOT\n#+end_dot\n1st cont.\n** Second\n2nd *contents*.\n\ncont.\n* Next First\none\n\ntwo\n",
//             """<section><h2>First</h2><p>1st contents.</p>%s<p>1st cont.</p><section><h3>Second</h3><p>2nd <b>contents</b>.</p><p>cont.</p></section></section><section><h2>Next First</h2><p>one</p><p>two</p></section>""".format(result))
//       }
//     }
  // }
  // "Paragraph" should {
  //   "prologue" which {
  //     "one paragraph" in {
  //       parse_orgmode_simple("First.\n",
  //           """<p>First.</p>""")
  //     }
  //     "three paragraphs" in {
  //       parse_orgmode_simple("First.\n\nSecond.\n\nThird.\n",
  //           """<p>First.</p><p>Second.</p><p>Third.</p>""")
  //     }
  //     "duplicate empty lines" in {
  //       parse_orgmode_simple("\nFirst.\n\n\nSecond.\n\n\nThird.\n\n",
  //           """<p>First.</p><p>Second.</p><p>Third.</p>""")
  //     }
  //   }
  //   "inside sections" which {
  //     "first,contents/second,contents" in {
  //       parse_orgmode_simple("* First\n1st contents.\n\ncont.\n** Second\n2nd *contents*.\n\ncont.\n* Next First\none\n\ntwo\n",
  //           """<section><h2>First</h2><p>1st contents.</p><p>cont.</p><section><h3>Second</h3><p>2nd <b>contents</b>.</p><p>cont.</p></section></section><section><h2>Next First</h2><p>one</p><p>two</p></section>""")
  //     }
  //   }
  // }
//   "Comment" should {
//     "comment #" in {
//       parse_orgmode_simple("abc\n#def\nghi",
//             """<p>abc ghi</p>""")
//     }
//     "comment section" in {
//       parse_orgmode_simple("* COMMENT abc\ndef\nghi\n* jkl",
//             """<section><h2>jkl</h2></section>""")
//     }
//     "comment block" in {
//       parse_orgmode_simple("abc\n#+BEGIN_COMMENT\ndef\n#+END_COMMENT\nghi\n",
//             """<p>abc ghi</p>""")
//     }
//     "comment block lowercase" in {
//       parse_orgmode_simple("abc\n#+begin_comment\ndef\n#+end_comment\nghi\n",
//             """<p>abc ghi</p>""")
//     }
//     "file:abc.png" in {
//       parse_orgmode_simple("file:abc.png",
//             """<p><img src="abc.png"/></p>""")
//     }
//     "file:abc.doc" in {
//       parse_orgmode_simple("file:abc.doc",
//             """<p><a href="abc.doc">abc.doc</a></p>""")
//     }
//     "<tt>" in {
//       parse_orgmode_simple("""<tt>abc</tt>""",
//             """<p><tt>abc</tt></p>""")
//     }
//   }
//   "Literal" should {
//     "<[ ]>" in {
//       parse_orgmode_simple("""<[<*>]>""",
//             """<p>&lt;*&gt;</p>""")
//     }
//     "<[ ]> with /" in {
//       parse_orgmode_simple("""<[/a/b/c]>""",
//             """<p>/a/b/c</p>""")
//     }
//     "<t>" in {
//       parse_orgmode_simple("""<t>*span*</t>""",
//             """<p>*span*</p>""")
//     }
//     "<span>" in {
//       parse_orgmode_simple("""<span>*span*</span>""",
//             """<p><span><b>span</b></span></p>""")
//     }
  }
//   "Terse" should {
//     "typical" which {
//       "underscoe" in {
//         parse_orgmode("register_provisional",
//           "<!DOCTYPE html><html><head/><body><p>register _provisional</p></body></html>"
//         )
//       }
//     }
//   }
  "include" should {
    "Include" which {
      "asciidoc style" in {
        Given("an AsciiDoc include directive")
        val source = """include::src/test/resources/abc.dox[]"""
        val expected = """<!DOCTYPE html><html><head/><body><p>X</p></body></html>"""

        When("Dox2Parser resolves the included SmartDox source")
        val rendered = Dox2Parser.parse(source).toString

        Then("the included document content is rendered")
        rendered shouldBe expected
      }
      "orgmode style" in {
        Given("an Org-mode include directive")
        val source = """#+INCLUDE: src/test/resources/abc.dox"""
        val expected = """<!DOCTYPE html><html><head/><body><p>X</p></body></html>"""

        When("Dox2Parser resolves the included SmartDox source")
        val rendered = Dox2Parser.parse(source).toString

        Then("the included document content is rendered")
        rendered shouldBe expected
      }
      "scala" in {
        Given("an AsciiDoc include directive for Scala source")
        val source = """include::src/test/resources/sample.scala[]"""
        val expected = """<!DOCTYPE html><html><head/><body><pre kind="scala" caption="sample.scala" kind="scala" caption="sample.scala" class="program">object x {}
</pre></body></html>"""

        When("Dox2Parser resolves the source include")
        val rendered = Dox2Parser.parse(source).toString

        Then("the rendered program block retains its established attributes")
        rendered shouldBe expected
      }
    }
  }

  private def _nodes(p: Dox): Vector[Dox] =
    p +: p.elements.toVector.flatMap(_nodes)
}
