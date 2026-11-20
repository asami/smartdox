package org.smartdox.lexidox

import io.circe.Json
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** The ordered wire representation. Optional members are omitted. */
object LexiDoxWire {
  def json(envelope: Envelope): Json = Json.fromFields(Vector(
    "schema" -> Json.fromString("lexidox-knowledge/1"),
    "spaces" -> Json.fromValues(envelope.spaces.map(_space)),
    "pages" -> Json.fromValues(envelope.pages.map(_page)),
    "references" -> Json.fromValues(envelope.references.map(_reference)),
    "diagnostics" -> Json.fromValues(envelope.diagnostics.map(_diagnostic))
  ) ++ envelope.extensions)

  def render(envelope: Envelope): String = json(envelope).noSpaces

  private def _space(p: Space): Json = Json.obj("id" -> Json.fromString(p.id), "iri" -> Json.fromString(p.iri))
  private def _label(p: Label): Json = Json.fromFields(Vector("text" -> Json.fromString(p.text)) ++
    p.language.toVector.map(x => "language" -> Json.fromString(x)))
  private def _position(p: Position): Json = Json.obj("line" -> Json.fromInt(p.line), "column" -> Json.fromInt(p.column))
  private def _span(p: Span): Json = Json.obj(
    "source" -> Json.fromString(p.source), "start" -> _position(p.start), "end" -> _position(p.end))
  private def _section(p: Section): Json = Json.obj(
    "kind" -> Json.fromString(p.kind), "name" -> Json.fromString(p.name),
    "original_heading" -> Json.fromString(p.originalHeading),
    "content" -> Json.obj("format" -> Json.fromString("smartdox-source/1"),
      "source" -> Json.fromString(p.content.source), "text" -> Json.fromString(p.content.text)),
    "span" -> _span(p.span))
  private def _property(p: Property): Json = Json.obj(
    "name" -> Json.fromString(p.name), "values" -> Json.fromValues(p.values.map(_value)))
  private def _value(p: Value): Json = {
    val (kind, value) = p match {
      case StringValue(v) => "string" -> Json.fromString(v)
      case NumberValue(v) => "number" -> Json.fromBigDecimal(v)
      case BooleanValue(v) => "boolean" -> Json.fromBoolean(v)
      case NullValue => "null" -> Json.Null
      case ArrayValue(v) => "array" -> Json.fromValues(v.map(_value))
      case ObjectValue(v) => "object" -> Json.fromValues(v.map(_property))
    }
    Json.obj("kind" -> Json.fromString(kind), "value" -> value)
  }
  private def _page(p: Page): Json = Json.fromFields(Vector(
    "profile" -> Json.fromString(p.profile), "space" -> Json.fromString(p.space),
    "space_iri" -> Json.fromString(p.spaceIri), "term_iri" -> Json.fromString(p.termIri),
    "concept_iri" -> Json.fromString(p.conceptIri), "page_iri" -> Json.fromString(p.pageIri),
    "source_document_iri" -> Json.fromString(p.sourceDocumentIri),
    "titles" -> Json.fromValues(p.titles.map(_label)), "aliases" -> Json.fromValues(p.aliases.map(_label))
  ) ++ p.conceptType.toVector.map(x => "concept_type" -> Json.fromString(x)) ++
    p.knowledgeForm.toVector.map(x => "knowledge_form" -> Json.fromString(x)) ++ Vector(
      "sections" -> Json.fromValues(p.sections.map(_section)),
      "metadata" -> Json.fromValues(p.metadata.map(_property))) ++ p.extensions)
  private def _candidate(p: Candidate): Json = Json.obj(
    "space" -> Json.fromString(p.space), "term_iri" -> Json.fromString(p.termIri),
    "concept_iri" -> Json.fromString(p.conceptIri), "page_iri" -> Json.fromString(p.pageIri))
  private def _scope(p: Scope): Json = p match {
    case AllSpaces => Json.obj("kind" -> Json.fromString("all"))
    case SpaceScope(space) => Json.obj("kind" -> Json.fromString("space"), "space" -> Json.fromString(space))
  }
  private def _resolution(p: Resolution): Json = p match {
    case Resolved(c) => Json.obj("status" -> Json.fromString("resolved"), "space" -> Json.fromString(c.space),
      "term_iri" -> Json.fromString(c.termIri), "concept_iri" -> Json.fromString(c.conceptIri),
      "page_iri" -> Json.fromString(c.pageIri))
    case Failed(indexes) => Json.obj("status" -> Json.fromString("failed"),
      "diagnostic_indexes" -> Json.fromValues(indexes.map(Json.fromInt)))
  }
  private def _reference(p: Reference): Json = Json.obj("label" -> Json.fromString(p.label),
    "span" -> _span(p.span), "scope" -> _scope(p.scope), "resolution" -> _resolution(p.resolution))
  private def _diagnostic(p: Diagnostic): Json = Json.fromFields(Vector(
    "code" -> Json.fromString(p.code), "severity" -> Json.fromString(p.severity),
    "message" -> Json.fromString(p.message)) ++ p.span.toVector.map(x => "span" -> _span(x)) ++
    p.value.toVector.map(x => "value" -> Json.fromString(x)) ++ Vector(
      "related" -> Json.fromValues(p.related.map(_span)),
      "candidates" -> Json.fromValues(p.candidates.map(_candidate))))
}
