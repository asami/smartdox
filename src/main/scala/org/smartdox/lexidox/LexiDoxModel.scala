package org.smartdox.lexidox

import java.net.URI
import java.text.Normalizer
import scala.util.Try
import io.circe.Json

/* @since Nov. 20, 2026 */
/** Ordered data in the version 1 producer envelope. */
object LexiDoxModel {
  final case class Position(line: Int, column: Int)
  final case class Span(source: String, start: Position, end: Position)
  final case class Space(id: String, iri: String)
  final case class SourceDocument(path: String, iri: String)
  final case class Configuration(spaces: Vector[Space], sourceDocuments: Vector[SourceDocument])
  final case class Label(text: String, language: Option[String] = None)
  final case class Content(source: String, text: String)
  final case class Section(kind: String, name: String, originalHeading: String, content: Content, span: Span)
  final case class Property(name: String, values: Vector[Value])
  sealed trait Value
  final case class StringValue(value: String) extends Value
  final case class NumberValue(value: BigDecimal) extends Value
  final case class BooleanValue(value: Boolean) extends Value
  case object NullValue extends Value
  final case class ArrayValue(value: Vector[Value]) extends Value
  final case class ObjectValue(value: Vector[Property]) extends Value
  final case class Page(
    profile: String,
    space: String,
    spaceIri: String,
    termIri: String,
    conceptIri: String,
    pageIri: String,
    sourceDocumentIri: String,
    titles: Vector[Label],
    aliases: Vector[Label],
    conceptType: Option[String],
    knowledgeForm: Option[String],
    sections: Vector[Section],
    metadata: Vector[Property],
    extensions: Vector[(String, Json)] = Vector.empty,
    presentation: Option[LexiDoxPresentation.Presentation] = None
  )
  final case class Candidate(space: String, termIri: String, conceptIri: String, pageIri: String)
  final case class Diagnostic(
    code: String,
    severity: String,
    message: String,
    span: Option[Span],
    value: Option[String],
    related: Vector[Span] = Vector.empty,
    candidates: Vector[Candidate] = Vector.empty
  )
  sealed trait Scope
  case object AllSpaces extends Scope
  final case class SpaceScope(space: String) extends Scope
  sealed trait Resolution
  final case class Resolved(candidate: Candidate) extends Resolution
  final case class Failed(diagnosticIndexes: Vector[Int]) extends Resolution
  final case class Reference(label: String, span: Span, scope: Scope, resolution: Resolution, visibleText: Option[String] = None)
  final case class Envelope(
    spaces: Vector[Space],
    pages: Vector[Page],
    references: Vector[Reference],
    diagnostics: Vector[Diagnostic],
    extensions: Vector[(String, Json)] = Vector.empty,
    wireSnapshot: Option[(Json, Json)] = None,
    presentationDiagnostics: Vector[Diagnostic] = Vector.empty,
    readDiagnostics: Vector[Diagnostic] = Vector.empty
  )
  final case class ReferenceInput(label: String, span: Span, explicitSpace: Option[String], documentSpace: Option[String],
    visibleText: Option[String] = None)
  final case class ReferenceResult(references: Vector[Reference], diagnostics: Vector[Diagnostic])

  val SECTION_NAMESPACE = "https://www.simplemodeling.org/lexidox/section/1/"

  def validSpaceId(id: String): Boolean = id.matches("[a-z0-9]+(?:-[a-z0-9]+)*")

  def validIri(iri: String): Boolean =
    Try(new URI(iri)).toOption.exists { uri =>
      uri.isAbsolute && Set("http", "https").contains(Option(uri.getScheme).getOrElse("")) &&
        Option(uri.getHost).exists(_.nonEmpty) && !iri.startsWith(SECTION_NAMESPACE)
    }

  def normalizedLabel(label: String): String = Normalizer.normalize(label.trim, Normalizer.Form.NFC)

  def validateRegistry(spaces: Vector[Space], location: Option[Span] = None): Vector[Diagnostic] = {
    val invalid = spaces.flatMap { space =>
      val id = if (validSpaceId(space.id)) Vector.empty else Vector(Diagnostic(
        "LEX_SPACE", "error", "Invalid Space identifier", location, Some(space.id)))
      val iri = if (validIri(space.iri)) Vector.empty else Vector(Diagnostic(
        "LEX_IDENTITY", "error", "Invalid Space IRI", location, Some(space.iri)))
      id ++ iri
    }
    val duplicateids = spaces.zipWithIndex.collect {
      case (space, index) if spaces.take(index).exists(_.id == space.id) =>
        Diagnostic("LEX_DUPLICATE", "error", "Duplicate Space identifier", location, Some(space.id))
    }
    val duplicateiris = spaces.zipWithIndex.collect {
      case (space, index) if spaces.take(index).exists(_.iri == space.iri) =>
        Diagnostic("LEX_DUPLICATE", "error", "Duplicate Space IRI", location, Some(space.iri))
    }
    invalid ++ duplicateids ++ duplicateiris
  }

  def resolveReferences(spaces: Vector[Space], pages: Vector[Page], inputs: Vector[ReferenceInput], diagnosticOffset: Int = 0): ReferenceResult = {
    val initial = ReferenceResult(Vector.empty, Vector.empty)
    inputs.foldLeft(initial) { (result, input) =>
      val scope = input.explicitSpace.orElse(input.documentSpace).fold[Scope](AllSpaces)(SpaceScope)
      val unknown = scope match {
        case SpaceScope(id) => !spaces.exists(_.id == id)
        case AllSpaces => false
      }
      val candidates = pages.filter { page =>
        val inscope = scope match {
          case SpaceScope(id) => page.space == id
          case AllSpaces => true
        }
        inscope && (page.titles ++ page.aliases).exists(x => normalizedLabel(x.text) == normalizedLabel(input.label))
      }.map(x => Candidate(x.space, x.termIri, x.conceptIri, x.pageIri)).distinct.sortBy(x => (x.space, x.pageIri))
      val diagnostic = if (input.label.trim.isEmpty || input.visibleText.exists(_.trim.isEmpty)) {
        Some(Diagnostic("LEX_REFERENCE_UNDEFINED", "error", "Lexical reference requires a nonempty term and visible text",
          Some(input.span), Some(if (input.label.trim.isEmpty) input.label else input.visibleText.getOrElse(""))))
      } else if (unknown) {
        Some(Diagnostic("LEX_SPACE", "error", "Unknown reference Space", Some(input.span), input.explicitSpace.orElse(input.documentSpace)))
      } else if (candidates.isEmpty) {
        Some(Diagnostic("LEX_REFERENCE_UNDEFINED", "error", "Undefined lexical reference", Some(input.span), Some(input.label)))
      } else if (candidates.size > 1) {
        Some(Diagnostic("LEX_REFERENCE_AMBIGUOUS", "error", "Ambiguous lexical reference", Some(input.span), Some(input.label), candidates = candidates))
      } else None
      val resolution = diagnostic.fold[Resolution](Resolved(candidates.head)) { _ =>
        Failed(Vector(diagnosticOffset + result.diagnostics.size))
      }
      result.copy(
        references = result.references :+ Reference(input.label, input.span, scope, resolution,
          resolution match {
            case Resolved(candidate) if pages.exists(x => x.pageIri == candidate.pageIri && x.presentation.isDefined) => Some(input.visibleText.getOrElse(""))
            case _ => None
          }),
        diagnostics = result.diagnostics ++ diagnostic.toVector
      )
    }
  }
}
