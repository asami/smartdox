package org.smartdox.lexidox

import java.nio.charset.StandardCharsets
import java.util.Base64
import io.circe.Json
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** One graph is the source for both RDF serializations. */
object LexiDoxGraph {
  sealed trait ObjectValue
  final case class Resource(iri: String) extends ObjectValue
  final case class Literal(value: String, language: Option[String] = None, datatype: Option[String] = None) extends ObjectValue
  final case class Triple(subject: String, predicate: String, value: ObjectValue)

  private val _lx = "https://www.simplemodeling.org/lexidox/ontology/1#"
  private val _rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
  private val _skos = "http://www.w3.org/2004/02/skos/core#"
  private val _prov = "http://www.w3.org/ns/prov#"
  private val _integer = "http://www.w3.org/2001/XMLSchema#integer"

  def sectionIri(pageIri: String, position: Int): String = SECTION_NAMESPACE +
    Base64.getUrlEncoder.withoutPadding.encodeToString(pageIri.getBytes(StandardCharsets.UTF_8)) + "/" + position

  def triples(envelope: Envelope): Vector[Triple] = {
    val spaces = envelope.spaces.map(x => Triple(x.iri, _rdf + "type", Resource(_lx + "KnowledgeSpace")))
    val pages = envelope.pages.flatMap { page =>
      val core = Vector(
        Triple(page.pageIri, _rdf + "type", Resource(_lx + "TermPage")),
        Triple(page.pageIri, _lx + "inSpace", Resource(page.spaceIri)),
        Triple(page.pageIri, _lx + "term", Resource(page.termIri)),
        Triple(page.pageIri, _lx + "concept", Resource(page.conceptIri)),
        Triple(page.pageIri, _prov + "wasDerivedFrom", Resource(page.sourceDocumentIri)),
        Triple(page.termIri, _rdf + "type", Resource(_lx + "Term")),
        Triple(page.conceptIri, _rdf + "type", Resource(_skos + "Concept"))
      )
      val labels = page.titles.map(x => Triple(page.termIri, _skos + "prefLabel", Literal(x.text, x.language))) ++
        page.aliases.map(x => Triple(page.termIri, _skos + "altLabel", Literal(x.text, x.language)))
      val classification = page.conceptType.toVector.map(x => Triple(page.pageIri, _lx + "conceptType", Literal(x))) ++
        page.knowledgeForm.toVector.map(x => Triple(page.pageIri, _lx + "knowledgeForm", Literal(x)))
      val sections = page.sections.zipWithIndex.flatMap { case (section, index) =>
        val iri = sectionIri(page.pageIri, index + 1)
        Vector(
          Triple(page.pageIri, _lx + "section", Resource(iri)),
          Triple(iri, _lx + "sectionName", Literal(section.name)),
          Triple(iri, _rdf + "value", Literal(section.content.text)),
          Triple(iri, _prov + "wasDerivedFrom", Resource(page.sourceDocumentIri)),
          Triple(iri, _lx + "startLine", Literal(section.span.start.line.toString, datatype = Some(_integer))),
          Triple(iri, _lx + "startColumn", Literal(section.span.start.column.toString, datatype = Some(_integer))),
          Triple(iri, _lx + "endLine", Literal(section.span.end.line.toString, datatype = Some(_integer))),
          Triple(iri, _lx + "endColumn", Literal(section.span.end.column.toString, datatype = Some(_integer)))
        )
      }
      core ++ labels ++ classification ++ sections
    }
    (spaces ++ pages).distinct
  }

  def turtle(envelope: Envelope): String = triples(envelope).map { triple =>
    val value = triple.value match {
      case Resource(iri) => "<" + iri + ">"
      case Literal(text, language, datatype) =>
        Json.fromString(text).noSpaces + language.map("@" + _).getOrElse("") +
          datatype.map(x => "^^<" + x + ">").getOrElse("")
    }
    "<" + triple.subject + "> <" + triple.predicate + "> " + value + " .\n"
  }.mkString

  def jsonLd(envelope: Envelope): String = Json.fromValues(triples(envelope).map { triple =>
    val value = triple.value match {
      case Resource(iri) => Json.obj("@id" -> Json.fromString(iri))
      case Literal(text, language, datatype) => Json.fromFields(Vector("@value" -> Json.fromString(text)) ++
        language.toVector.map(x => "@language" -> Json.fromString(x)) ++
        datatype.toVector.map(x => "@type" -> Json.fromString(x)))
    }
    Json.obj("@id" -> Json.fromString(triple.subject), triple.predicate -> Json.arr(value))
  }).noSpaces
}
