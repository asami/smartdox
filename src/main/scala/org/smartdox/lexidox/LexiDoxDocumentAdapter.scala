package org.smartdox.lexidox

import scala.util.Try
import scala.collection.JavaConverters._
import com.typesafe.config.{Config => Hocon}
import org.goldenport.parser.{LogicalBlocks, LogicalSection}
import org.smartdox.{Document, Dox, I18NFragment}
import org.goldenport.i18n.LocaleUtils
import org.smartdox.structure.StructureObject
import org.smartdox.parser.Dox2Parser
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Converts parser-produced documents into candidate entries.
  * The adapter fails closed for metadata it cannot yet retain faithfully.
  */
object LexiDoxDocumentAdapter {
  final case class Input(path: String, document: Document)
  final case class Result(entries: Vector[LexiDoxProducer.Entry], diagnostics: Vector[Diagnostic],
    presentationDiagnostics: Vector[Diagnostic] = Vector.empty)

  def convert(configuration: Configuration, inputs: Vector[Input]): Result =
    inputs.foldLeft(Result(Vector.empty, Vector.empty)) { (result, input) =>
      val metadata = input.document.head.metadata
      val source = metadata.lexidoxSource.map(_.source)
      val properties = metadata.properties
      val converted = for {
        text <- source
        hocon <- properties
        if hocon.hasPathOrNull("lexidox.version")
      } yield _convert(configuration, input, text, hocon)
      converted.fold(result) { item =>
        result.copy(entries = result.entries ++ item.entries, diagnostics = result.diagnostics ++ item.diagnostics,
          presentationDiagnostics = result.presentationDiagnostics ++ item.presentationDiagnostics)
      }
    }

  private def _convert(configuration: Configuration, input: Input, source: String, hocon: Hocon): Result = {
    val title = input.document.head.metadata.getTitleStringDefault.getOrElse("")
    val authoredtitle = input.document.head.metadata.lexidoxSource.flatMap(_.title).
      map(x => Span(input.path, x.start, x.end))
    val titlespan = authoredtitle.getOrElse(
      Span(input.path, Position(1, 1), Position(1, title.codePointCount(0, title.length) + 1)))
    val declarations = input.document.head.metadata.lexidoxDeclarations
    def _span_(name: String, value: Boolean = true): Option[Span] = declarations.flatMap { source =>
      source.declarations.reverse.find(_.name == name).map { declaration =>
        val start = if (value) declaration.valueStart else declaration.keyStart
        val end = if (value) declaration.valueEnd else declaration.keyEnd
        Span(input.path, Position(start.line + source.firstLine - 1, start.column),
          Position(end.line + source.firstLine - 1, end.column))
      }
    }
    def _error_(code: String, message: String, value: String, name: String = ""): Diagnostic = {
      val span = if (name.nonEmpty && hocon.hasPathOrNull("lexidox." + name)) _span_(name)
        else authoredtitle
      Diagnostic(code, "error", message, span, Some(value))
    }
    val reserved = Set("version", "profile", "space", "term_iri", "concept_iri", "page_iri", "concept_type", "term_type", "knowledge_form")
    val duplicateerrors = declarations.toVector.flatMap { source =>
      source.declarations.zipWithIndex.flatMap { case (declaration, index) =>
        if (!reserved(declaration.name)) Vector.empty
        else source.declarations.take(index).find(_.name == declaration.name).toVector.map { first =>
          def _key_span_(item: LexiDoxOrderedProperties.Declaration): Span = Span(input.path,
            Position(item.keyStart.line + source.firstLine - 1, item.keyStart.column),
            Position(item.keyEnd.line + source.firstLine - 1, item.keyEnd.column))
          Diagnostic("LEX_DUPLICATE", "error", "Duplicate LexiDox declaration", Some(_key_span_(declaration)),
            Some(declaration.name), Vector(_key_span_(first)))
        }
      }
    }
    val version = Try(hocon.getInt("lexidox.version")).toOption
    val versionerrors = if (version.contains(1)) Vector.empty else
      Vector(_error_("LEX_VERSION", "Unsupported or invalid LexiDox version", version.fold("")(_.toString), "version"))
    val pagekeys = Vector("profile", "term_iri", "concept_iri", "page_iri")
    val ispage = pagekeys.exists(x => hocon.hasPathOrNull("lexidox." + x))
    if (!ispage) {
      val missing = if (declarations.isDefined) Vector.empty else Vector(Diagnostic(
        "LEX_METADATA_CONFLICT", "error", "LexiDox declaration locations unavailable", None, Some("HEAD")))
      Result(Vector.empty, versionerrors ++ duplicateerrors ++ missing)
    }
    else {
      def _string_(key: String): Option[String] = Try(hocon.getString("lexidox." + key)).toOption.map(_.trim).filter(_.nonEmpty)
      val profile = _string_("profile")
      val space = _string_("space")
      val term = _string_("term_iri")
      val concept = _string_("concept_iri")
      val page = _string_("page_iri")
      val sourceiri = configuration.sourceDocuments.find(_.path == input.path).map(_.iri)
      val spaceentry = space.flatMap(id => configuration.spaces.find(_.id == id))
      val required = Vector(
        if (profile.isEmpty) Some(_error_("LEX_PROFILE", "Missing profile", "profile", "profile")) else None,
        if (spaceentry.isEmpty) Some(_error_("LEX_SPACE", "Missing or unknown Space", space.getOrElse(""), "space")) else None,
        if (term.isEmpty) Some(_error_("LEX_IDENTITY", "Missing Term IRI", "term_iri", "term_iri")) else None,
        if (concept.isEmpty) Some(_error_("LEX_IDENTITY", "Missing Concept IRI", "concept_iri", "concept_iri")) else None,
        if (page.isEmpty) Some(_error_("LEX_IDENTITY", "Missing page IRI", "page_iri", "page_iri")) else None,
        if (sourceiri.isEmpty) Some(_error_("LEX_IDENTITY", "Missing configured source document IRI", input.path)) else None
      ).flatten
      val ordered = input.document.head.metadata.lexidoxProperties
      val fidelity = if (ordered.isDefined && declarations.isDefined) Vector.empty else Vector(_error_("LEX_METADATA_CONFLICT",
        "HEAD metadata cannot be retained in authored order", "HEAD"))
      val headtype = _string_("concept_type").map(_.toLowerCase(java.util.Locale.ROOT))
      val legacytype = _string_("term_type").map(_.toLowerCase(java.util.Locale.ROOT))
      val conflict = (headtype, legacytype) match {
        case (Some(a), Some(b)) if a != b => Vector(_error_("LEX_METADATA_CONFLICT", "Conflicting concept type aliases", a + " / " + b, "concept_type"))
        case _ => Vector.empty
      }
      val headings = input.document.head.metadata.lexidoxSource.toVector.flatMap(_.headings)
      val sectionlines = if (headings.nonEmpty) headings.map(_.line) else _heading_lines(source)
      val sections = LexiDoxSections.extract(input.document, source, input.path, sectionlines, headings)
      val sectionerrors = sections.left.toOption.toVector.map(x => _error_("LEX_SECTION_UNKNOWN", x, "section"))
      val invalidprofile = profile.toVector.filterNot(_ == "simplemodeling-v1").map(x =>
        _error_("LEX_PROFILE", "Unknown profile", x, "profile"))
      val invalididentities = declarations.toVector.flatMap { source =>
        source.declarations.filter(x => Set("term_iri", "concept_iri", "page_iri")(x.name)).flatMap { declaration =>
          val value = Try(com.typesafe.config.ConfigFactory.parseString("x = " + declaration.value).getString("x")).
            getOrElse(declaration.value)
          if (validIri(value)) Vector.empty else {
            val start = declaration.valueStart
            val end = declaration.valueEnd
            val span = Span(input.path, Position(start.line + source.firstLine - 1, start.column),
              Position(end.line + source.firstLine - 1, end.column))
            Vector(Diagnostic("LEX_IDENTITY", "error", "Invalid identity IRI", Some(span), Some(value)))
          }
        }
      }
      val invalidform = _string_("knowledge_form").toVector.map(_.toLowerCase(java.util.Locale.ROOT)).
        filterNot(_ == "pattern").map(x => _error_("LEX_FORM", "Unknown knowledge form", x, "knowledge_form"))
      val invalidtype = Vector("concept_type" -> headtype, "term_type" -> legacytype).flatMap { case (name, value) =>
        value.toVector.filterNot(_.matches("[a-z][a-z0-9_-]*")).map(x =>
          _error_("LEX_METADATA_CONFLICT", "Invalid concept type", x, name))
      }
      val errors = versionerrors ++ duplicateerrors ++ required ++ invalidprofile ++ invalididentities ++ invalidform ++ invalidtype ++ fidelity ++ conflict ++ sectionerrors
      if (errors.nonEmpty) Result(Vector.empty, errors)
      else {
        val entry = Page(profile.get, space.get, spaceentry.get.iri, term.get, concept.get, page.get, sourceiri.get,
          _titles(input.document, title), _aliases(input.document, ordered.get), headtype.orElse(legacytype), _string_("knowledge_form").map(_.toLowerCase(java.util.Locale.ROOT)),
          sections.toOption.get, ordered.get.filterNot(_.name == "lexidox"))
        val presentation = declarations.map(x => LexiDoxPresentation.parse(entry, x.declarations, x.firstLine, input.path)).
          getOrElse((None, Vector.empty[Diagnostic]))
        Result(Vector(LexiDoxProducer.Entry(entry.copy(presentation = presentation._1), titlespan,
          Vector("space", "term_iri", "page_iri").flatMap(name => _span_(name).map(name -> _)), authoredtitle.isDefined)),
          Vector.empty, presentation._2)
      }
    }
  }

  private def _titles(document: Document, fallback: String): Vector[Label] = {
    val fragment = document.head.title.orElse(document.head.metadata.title)
    val labels = fragment.toVector.flatMap { value =>
      val locales = (value.contents.localeVector.map(_._1) ++ value.contents.map.keys.toVector ++
        Vector(java.util.Locale.ENGLISH, java.util.Locale.JAPANESE)).distinct.
        filter(locale => locale != LocaleUtils.C && value.hasExactSource(locale)).sortBy(_.toLanguageTag)
      if (locales.isEmpty) {
        val language = document.head.metadata.properties.toVector.flatMap { hocon =>
          Vector("language", "lang").flatMap(key => Try(hocon.getString(key)).toOption)
        }.headOption.map(java.util.Locale.forLanguageTag).map(_.toLanguageTag).filterNot(_ == "und")
        Vector(Label(value.distillStringDefault, language))
      }
      else locales.map(locale => Label(Dox.toPlainText(value.distillExact(locale)), Some(locale.toLanguageTag)))
    }.filter(_.text.trim.nonEmpty)
    if (labels.nonEmpty) labels else Vector(Label(fallback))
  }

  private def _aliases(document: Document, properties: Vector[Property]): Vector[Label] = {
    def _values_(values: Vector[Value], language: Option[String]): Vector[Label] = values.flatMap {
      case StringValue(value) if value.trim.nonEmpty => Vector(Label(value, language))
      case ArrayValue(items) => _values_(items, language)
      case ObjectValue(items) => items.flatMap { item =>
        val tag = java.util.Locale.forLanguageTag(item.name).toLanguageTag
        if (tag == "und") Vector.empty else _values_(item.values, Some(tag))
      }
      case _ => Vector.empty
    }
    val metadata = properties.filter(_.name == "aliases").flatMap(x => _values_(x.values, None))
    val schema = StructureObject.Builder.Config.Schema.create(
      List("aliases", "abbreviation", "acronym"),
      List("definition", "reference", "brief", "remarks"))
    val structure = StructureObject.create(StructureObject.Builder.Config(schema), document)
    val body = structure.getAsI18NValue("aliases").toVector.flatMap { value =>
      val hangar = value.toI18NHangar
      val common = hangar.commons.map(x => Label(x))
      val localized = hangar.map.toVector.sortBy(_._1.toLanguageTag).flatMap { case (locale, values) =>
        values.map(x => Label(x, Some(locale.toLanguageTag)))
      }
      common ++ localized
    }
    (metadata ++ body).filter(_.text.trim.nonEmpty).distinct
  }

  private def _heading_lines(source: String): Vector[Int] = {
    val blocks = LogicalBlocks.parse(Dox2Parser.Config.default.blocksConfig, source)
    val sections = blocks.sections.flatMap { section =>
      if (section.mark.contains("=")) section.blocks.sections else Vector(section)
    }
    sections.flatMap(_.location.flatMap(_.line))
  }
}
