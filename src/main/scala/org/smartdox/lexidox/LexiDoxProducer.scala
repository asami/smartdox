package org.smartdox.lexidox

import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Combines parsed entries in input order, validating before reference resolution. */
object LexiDoxProducer {
  final case class Entry(page: Page, titleSpan: Span, identitySpans: Vector[(String, Span)] = Vector.empty,
    hasAuthoredTitle: Boolean = true) {
    def identitySpan(name: String): Option[Span] = identitySpans.find(_._1 == name).map(_._2).
      orElse(if (hasAuthoredTitle) Some(titleSpan) else None)
  }

  def produce(configuration: Configuration, entries: Vector[Entry], references: Vector[ReferenceInput], initialDiagnostics: Vector[Diagnostic] = Vector.empty): Envelope = {
    val registrydiagnostics = validateRegistry(configuration.spaces)
    val initial = (Vector.empty[Page], initialDiagnostics ++ registrydiagnostics, Vector.empty[Entry])
    val (pages, diagnostics, _) = entries.foldLeft(initial) { case ((accepted, errors, previous), entry) =>
      val page = entry.page
      val registry = configuration.spaces.find(_.id == page.space)
      val spacedisposition = registry match {
        case None => Vector(Diagnostic("LEX_SPACE", "error", "Unknown page Space", entry.identitySpan("space"), Some(page.space)))
        case Some(space) if space.iri != page.spaceIri =>
          Vector(Diagnostic("LEX_IDENTITY", "error", "Page Space IRI differs from registry", None, Some(page.spaceIri)))
        case _ => Vector.empty
      }
      val checked = LexiDoxValidation.validateEntry(entry, previous) ++ spacedisposition
      val valid = registrydiagnostics.isEmpty && !checked.exists(_.severity == "error")
      (if (valid) accepted :+ page else accepted, errors ++ checked, previous :+ entry)
    }
    val resolved = resolveReferences(configuration.spaces, pages, references, diagnostics.size)
    Envelope(if (registrydiagnostics.isEmpty) configuration.spaces else Vector.empty,
      pages, resolved.references, diagnostics ++ resolved.diagnostics)
  }
}
