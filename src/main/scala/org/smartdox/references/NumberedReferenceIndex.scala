package org.smartdox.references

import org.goldenport.parser.ParseLocation
import org.smartdox._
import org.smartdox.diagnostics.{RenderingDiagnosticStage, StructuredRenderingDiagnostic}

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */
sealed trait NumberedTargetKind
object NumberedTargetKind {
  case object Figure extends NumberedTargetKind
  case object Table extends NumberedTargetKind
  case object Appendix extends NumberedTargetKind
  case object AppendixSection extends NumberedTargetKind
  case object Unnumbered extends NumberedTargetKind
  case object Invalid extends NumberedTargetKind
}

case class NumberedTarget(
  kind: NumberedTargetKind,
  number: String,
  label: Option[String],
  location: Option[ParseLocation],
  node: Dox
)

case class ResolvedNumberedReference(reference: NumberedReference, target: NumberedTarget)

case class NumberedReferenceIndex(
  targets: Vector[NumberedTarget],
  references: Vector[ResolvedNumberedReference]
) {
  def target(label: String): Option[NumberedTarget] =
    targets.find(x => x.label.contains(label) && x.kind != NumberedTargetKind.Invalid &&
      x.kind != NumberedTargetKind.Unnumbered)
}

object NumberedReferenceIndex {
  /** The input must already have includes expanded and the desired locale selected. */
  def build(document: Document): Either[Vector[StructuredRenderingDiagnostic], NumberedReferenceIndex] = {
    var targets = Vector.empty[NumberedTarget]
    var references = Vector.empty[NumberedReference]
    var diagnostics = Vector.empty[StructuredRenderingDiagnostic]
    var figurecount = 0
    var tablecount = 0
    var appendixcount = 0
    var appendixactive = false
    var appendixpending = false
    var appendixlocation: Option[ParseLocation] = None
    var appendixseen = false
    var labelpending: Option[SectionLabelMarker] = None
    var sectioncounts = Vector.empty[Int]

    def _diagnostic_(code: String, token: String, location: Option[ParseLocation], cause: String): Unit = {
      diagnostics :+= StructuredRenderingDiagnostic(
        code = code,
        stage = RenderingDiagnosticStage.Parse,
        sourceIdentity = location.flatMap(_.uri).map(_.toString),
        line = location.flatMap(_.line),
        column = location.flatMap(_.offset),
        tokenContext = Some(token.take(160)),
        cause = cause,
        terminal = true,
        retryable = false
      )
    }

    def _add_(kind: NumberedTargetKind, number: String, label: Option[String], node: Dox, location: Option[ParseLocation]): Unit = {
      if (kind != NumberedTargetKind.Invalid && kind != NumberedTargetKind.Unnumbered) {
        label.foreach { name =>
          if (!NumberedReferenceSyntax.isValidLabel(name))
            _diagnostic_("document.reference.invalid-label", name, location, "invalid-label")
          else targets.find(x => x.label.contains(name) && x.kind != NumberedTargetKind.Invalid &&
            x.kind != NumberedTargetKind.Unnumbered).foreach { previous =>
            val prior = previous.location.map(_.show).getOrElse("unknown")
            _diagnostic_("document.reference.duplicate-label", name, location, "earlier-definition=" + prior)
          }
        }
      }
      targets :+= NumberedTarget(kind, number, label, location, node)
    }

    def _is_excluded_(node: Dox): Boolean =
      node.attribute("hidden").isDefined || node.attribute("aria-hidden").contains("true") ||
        node.attribute("role").exists(x => x == "presentation" || x == "none")

    def _walk_(node: Dox, depth: Int): Unit = {
      if (!_is_excluded_(node)) {
        val transparent = node.isInstanceOf[Fragment]
        val annotation = node.isInstanceOf[AppendixMarker] || node.isInstanceOf[SectionLabelMarker]
        if ((appendixpending || labelpending.nonEmpty) && !transparent && !annotation && !node.isInstanceOf[Section]) {
          val location = labelpending.flatMap(_.location).orElse(node.location)
          _diagnostic_("document.syntax.invalid", "annotation", location, "annotation-requires-following-section")
          appendixpending = false
          labelpending = None
        }
        node match {
        case m: AppendixMarker =>
          if (appendixseen || m.value.trim.nonEmpty || labelpending.nonEmpty)
            _diagnostic_("document.syntax.invalid", m.value, m.location, "invalid-appendix-marker")
          appendixseen = true
          appendixpending = true
          appendixlocation = m.location
        case m: SectionLabelMarker =>
          if (labelpending.nonEmpty)
            _diagnostic_("document.syntax.invalid", m.label, m.location, "multiple-section-labels")
          labelpending = Some(m)
        case m: NumberedReference => references :+= m
        case m: I18NFragment => m.distill(None).foreach(x => _walk_(x, depth))
        case m: Figure =>
          if (m.caption.nonEmpty) {
            figurecount += 1
            _add_(NumberedTargetKind.Figure, figurecount.toString, m.label, m, m.location)
          } else if (m.label.nonEmpty) {
            _add_(NumberedTargetKind.Unnumbered, "", m.label, m, m.location)
          }
          m.elements.foreach(x => _walk_(x, depth))
        case m: Table =>
          if (m.caption.nonEmpty) {
            tablecount += 1
            _add_(NumberedTargetKind.Table, tablecount.toString, m.label, m, m.location)
          } else if (m.label.nonEmpty) {
            _add_(NumberedTargetKind.Unnumbered, "", m.label, m, m.location)
          }
          m.elements.foreach(x => _walk_(x, depth))
        case m: Img if m.getId.nonEmpty =>
          _add_(NumberedTargetKind.Unnumbered, "", m.getId.map(_.id), m, m.location)
        case m: Section =>
          if (appendixpending && depth == 0) {
            appendixactive = true
            appendixpending = false
          } else if (appendixpending) {
            _diagnostic_("document.syntax.invalid", "#+APPENDIX:", m.location, "appendix-requires-top-level-section")
            appendixpending = false
          }
          val label = labelpending.map(_.label).orElse(m.getId.map(_.id))
          val location = labelpending.flatMap(_.location).orElse(m.location)
          labelpending = None
          if (appendixactive) {
            if (depth == 0) {
              appendixcount += 1
              sectioncounts = Vector.empty
            } else {
              val prefix = sectioncounts.padTo(depth, 0).take(depth)
              sectioncounts = prefix.updated(depth - 1, prefix(depth - 1) + 1)
            }
            val root = NumberedReferenceSyntax.appendixNumber(appendixcount).getOrElse("")
            val number = (Vector(root) ++ sectioncounts.map(_.toString)).mkString(".")
            val kind = if (depth == 0) NumberedTargetKind.Appendix else NumberedTargetKind.AppendixSection
            _add_(kind, number, label, m, location)
          } else if (label.nonEmpty) {
            _add_(NumberedTargetKind.Invalid, "", label, m, location)
          }
          m.title.foreach(x => _walk_(x, depth + 1))
          m.contents.foreach(x => _walk_(x, depth + 1))
        case m if m.getId.nonEmpty =>
          _add_(NumberedTargetKind.Invalid, "", m.getId.map(_.id), m, m.location)
          m.elements.foreach(x => _walk_(x, depth))
        case m => m.elements.foreach(x => _walk_(x, depth))
        }
      }
    }

    if (!_is_excluded_(document.body))
      document.body.contents.foreach(x => _walk_(x, 0))
    if (appendixpending)
      _diagnostic_("document.syntax.invalid", "#+APPENDIX:", appendixlocation, "appendix-requires-top-level-section")
    labelpending.foreach(x => _diagnostic_("document.syntax.invalid", x.label, x.location, "label-requires-section"))
    val resolved = references.flatMap { reference =>
      NumberedReferenceSyntax.referenceLabel(reference.target) match {
        case None =>
          _diagnostic_("document.reference.invalid-label", reference.target, reference.location, "invalid-label")
          None
        case Some(label) =>
          val numbered = targets.find(x => x.label.contains(label) && x.kind != NumberedTargetKind.Invalid &&
            x.kind != NumberedTargetKind.Unnumbered)
          val found = numbered.orElse(targets.find(_.label.contains(label)))
          found match {
          case None =>
            _diagnostic_("document.reference.undefined", label, reference.location, "undefined-target")
            None
          case Some(target) if target.kind == NumberedTargetKind.Unnumbered =>
            _diagnostic_("document.reference.unnumbered-target", label, reference.location, "unnumbered-target")
            None
          case Some(target) if target.kind == NumberedTargetKind.Invalid =>
            _diagnostic_("document.reference.invalid-target", label, reference.location, "invalid-target")
            None
          case Some(target) => Some(ResolvedNumberedReference(reference, target))
        }
      }
    }
    if (diagnostics.nonEmpty) Left(diagnostics) else Right(NumberedReferenceIndex(targets, resolved))
  }
}
