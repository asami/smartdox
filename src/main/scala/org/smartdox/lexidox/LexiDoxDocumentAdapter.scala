package org.smartdox.lexidox

import scala.util.Try
import scala.collection.JavaConverters._
import com.typesafe.config.{Config => Hocon}
import org.goldenport.parser.{LogicalBlocks, LogicalSection}
import org.smartdox.Document
import org.smartdox.parser.Dox2Parser
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Converts parser-produced documents into candidate entries.
  * The adapter fails closed for metadata it cannot yet retain faithfully.
  */
object LexiDoxDocumentAdapter {
  final case class Input(path: String, document: Document)
  final case class Result(entries: Vector[LexiDoxProducer.Entry], diagnostics: Vector[Diagnostic])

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
        result.copy(entries = result.entries ++ item.entries, diagnostics = result.diagnostics ++ item.diagnostics)
      }
    }

  private def _convert(configuration: Configuration, input: Input, source: String, hocon: Hocon): Result = {
    val title = input.document.head.metadata.getTitleStringDefault.getOrElse("")
    val titlespan = Span(input.path, Position(1, 1), Position(1, title.codePointCount(0, title.length) + 1))
    def _error_(code: String, message: String, value: String): Diagnostic =
      Diagnostic(code, "error", message, Some(titlespan), Some(value))
    val version = Try(hocon.getInt("lexidox.version")).toOption
    val versionerrors = if (version.contains(1)) Vector.empty else
      Vector(_error_("LEX_VERSION", "Unsupported or invalid LexiDox version", version.fold("")(_.toString)))
    val pagekeys = Vector("profile", "term_iri", "concept_iri", "page_iri")
    val ispage = pagekeys.exists(x => hocon.hasPathOrNull("lexidox." + x))
    if (!ispage) Result(Vector.empty, versionerrors)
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
        if (profile.isEmpty) Some(_error_("LEX_PROFILE", "Missing profile", "profile")) else None,
        if (spaceentry.isEmpty) Some(_error_("LEX_SPACE", "Missing or unknown Space", space.getOrElse(""))) else None,
        if (term.isEmpty) Some(_error_("LEX_IDENTITY", "Missing Term IRI", "term_iri")) else None,
        if (concept.isEmpty) Some(_error_("LEX_IDENTITY", "Missing Concept IRI", "concept_iri")) else None,
        if (page.isEmpty) Some(_error_("LEX_IDENTITY", "Missing page IRI", "page_iri")) else None,
        if (sourceiri.isEmpty) Some(_error_("LEX_IDENTITY", "Missing configured source document IRI", input.path)) else None
      ).flatten
      val unknownmetadata = hocon.root.keySet.asScala.toVector.filterNot(_ == "lexidox")
      val fidelity = unknownmetadata.map(key => _error_("LEX_METADATA_CONFLICT",
        "Ordered metadata retention is not available for this property", key))
      val headtype = _string_("concept_type").map(_.toLowerCase(java.util.Locale.ROOT))
      val legacytype = _string_("term_type").map(_.toLowerCase(java.util.Locale.ROOT))
      val conflict = (headtype, legacytype) match {
        case (Some(a), Some(b)) if a != b => Vector(_error_("LEX_METADATA_CONFLICT", "Conflicting concept type aliases", a + " / " + b))
        case _ => Vector.empty
      }
      val sectionlines = _heading_lines(source)
      val sections = LexiDoxSections.extract(input.document, source, input.path, sectionlines)
      val sectionerrors = sections.left.toOption.toVector.map(x => _error_("LEX_SECTION_UNKNOWN", x, "section"))
      val errors = versionerrors ++ required ++ fidelity ++ conflict ++ sectionerrors
      if (errors.nonEmpty) Result(Vector.empty, errors)
      else {
        val entry = Page(profile.get, space.get, spaceentry.get.iri, term.get, concept.get, page.get, sourceiri.get,
          Vector(Label(title)), Vector.empty, headtype.orElse(legacytype), _string_("knowledge_form").map(_.toLowerCase(java.util.Locale.ROOT)),
          sections.toOption.get, Vector.empty)
        Result(Vector(LexiDoxProducer.Entry(entry, titlespan)), Vector.empty)
      }
    }
  }

  private def _heading_lines(source: String): Vector[Int] = {
    val blocks = LogicalBlocks.parse(Dox2Parser.Config.default.blocksConfig, source)
    val sections = blocks.sections.flatMap { section =>
      if (section.mark.contains("=")) section.blocks.sections else Vector(section)
    }
    sections.flatMap(_.location.flatMap(_.line))
  }
}
