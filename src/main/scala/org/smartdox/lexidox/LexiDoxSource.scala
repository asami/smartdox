package org.smartdox.lexidox

import org.goldenport.parser.ParseLocation

/* @since Nov. 20, 2026 */
/** Parser event locations retained separately from the ordinary Dox inline tree. */
final case class LexiDoxOccurrence(
  term: Option[String],
  space: Option[String],
  start: Option[ParseLocation],
  end: Option[ParseLocation]
)
final case class LexiDoxHeading(name: String, line: Int)
final case class LexiDoxTitle(start: LexiDoxModel.Position, end: LexiDoxModel.Position)
final case class LexiDoxSource(source: String, occurrences: Vector[LexiDoxOccurrence] = Vector.empty,
  headings: Vector[LexiDoxHeading] = Vector.empty, title: Option[LexiDoxTitle] = None)
