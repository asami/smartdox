package org.smartdox.lexidox

import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Validation of an already parsed page; errors prevent publication of that page. */
object LexiDoxValidation {
  private val _ordinary = Set("DEFINITION", "SOURCE", "CONTEXT", "RELATIONS", "SIMPLEMODELING", "EXTENSION", "CONSTRAINTS", "REFERENCES")
  private val _pattern = Set("PROBLEM", "SOLUTION", "CONSEQUENCES")

  def canonicalSection(heading: String): Option[String] = {
    if (heading == "SimpleModeling") Some("SIMPLEMODELING")
    else if (heading.exists(_.isLetter) && heading.filter(_.isLetter).forall(_.isUpper)) Some(heading)
    else None
  }

  /** Use authored identity declarations for cross-page collision diagnostics. */
  def validateEntry(entry: LexiDoxProducer.Entry, previous: Vector[LexiDoxProducer.Entry]): Vector[Diagnostic] = {
    val page = entry.page
    val duplicatepage = previous.find(_.page.pageIri == page.pageIri).toVector.map { first =>
      Diagnostic("LEX_DUPLICATE", "error", "Duplicate page IRI", entry.identitySpan("page_iri"),
        Some(page.pageIri), first.identitySpan("page_iri").toVector)
    }
    val duplicateterm = previous.find(x => x.page.space == page.space && x.page.termIri == page.termIri).toVector.map { first =>
      Diagnostic("LEX_DUPLICATE", "error", "Duplicate Space and Term", entry.identitySpan("term_iri"),
        Some(page.termIri), first.identitySpan("term_iri").toVector)
    }
    val checked = validatePage(page, entry.titleSpan, Vector.empty).map { diagnostic =>
      if (!entry.hasAuthoredTitle && diagnostic.span.contains(entry.titleSpan)) diagnostic.copy(span = None)
      else diagnostic
    }
    checked ++ duplicatepage ++ duplicateterm
  }

  def validatePage(page: Page, titleSpan: Span, previous: Vector[(Page, Span)]): Vector[Diagnostic] = {
    def _error_(code: String, message: String, value: String, span: Span = titleSpan, related: Vector[Span] = Vector.empty): Diagnostic =
      Diagnostic(code, "error", message, Some(span), Some(value), related)
    val profile = if (page.profile == "simplemodeling-v1") Vector.empty else
      Vector(_error_("LEX_PROFILE", "Unknown or missing profile", page.profile))
    val identities = Vector(page.spaceIri, page.termIri, page.conceptIri, page.pageIri, page.sourceDocumentIri).
      filterNot(validIri).map(x => _error_("LEX_IDENTITY", "Invalid identity IRI", x))
    val sourceidentity = if (Vector(page.spaceIri, page.termIri, page.conceptIri, page.pageIri).contains(page.sourceDocumentIri))
      Vector(_error_("LEX_IDENTITY", "Source document identity must be distinct", page.sourceDocumentIri)) else Vector.empty
    val id = if (validSpaceId(page.space)) Vector.empty else Vector(_error_("LEX_SPACE", "Invalid Space identifier", page.space))
    val form = page.knowledgeForm.toVector.filterNot(_ == "pattern").map(x => _error_("LEX_FORM", "Unknown knowledge form", x))
    val classification = page.conceptType.toVector.filterNot(x => x.matches("[a-z][a-z0-9_-]*")).
      map(x => _error_("LEX_METADATA_CONFLICT", "Invalid concept type", x))
    val duplicatepage = previous.find(_._1.pageIri == page.pageIri).toVector.map { case (_, span) =>
      _error_("LEX_DUPLICATE", "Duplicate page IRI", page.pageIri, related = Vector(span))
    }
    val duplicateterm = previous.find { case (p, _) => p.space == page.space && p.termIri == page.termIri }.
      toVector.map { case (_, span) => _error_("LEX_DUPLICATE", "Duplicate Space and Term", page.termIri, related = Vector(span)) }
    val standard = page.sections.filter(_.kind == "standard")
    val allowed = _ordinary ++ (if (page.knowledgeForm.contains("pattern")) _pattern else Set.empty[String])
    val unknown = standard.filterNot(x => allowed(x.name)).map(x =>
      _error_("LEX_SECTION_UNKNOWN", "Unknown standard section", x.originalHeading, x.span))
    val duplicate = standard.zipWithIndex.flatMap { case (section, index) =>
      standard.take(index).find(_.name == section.name).toVector.map(first =>
        _error_("LEX_SECTION_DUPLICATE", "Duplicate standard section", section.originalHeading, section.span, Vector(first.span)))
    }
    val empty = standard.filter(_.content.text.trim.isEmpty).map(x =>
      _error_("LEX_SECTION_EMPTY", "Empty standard section", x.originalHeading, x.span))
    val required = if (page.knowledgeForm.contains("pattern")) Vector("DEFINITION", "CONTEXT", "PROBLEM", "SOLUTION") else Vector("DEFINITION")
    val missing = required.filterNot(name => standard.exists(_.name == name)).map(x =>
      _error_("LEX_SECTION_REQUIRED", "Required section missing", x))
    val recommended = if (page.knowledgeForm.contains("pattern") && !standard.exists(_.name == "CONSEQUENCES"))
      Vector(Diagnostic("LEX_SECTION_RECOMMENDED", "warning", "Recommended section missing", Some(titleSpan), Some("CONSEQUENCES")))
    else Vector.empty
    profile ++ id ++ identities ++ sourceidentity ++ form ++ classification ++ duplicatepage ++ duplicateterm ++ unknown ++ duplicate ++ empty ++ missing ++ recommended
  }
}
