package org.smartdox.lexidox

import org.smartdox.{Document, Section => DoxSection}
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Builds ordered source fragments from parser-classified section boundaries. */
object LexiDoxSections {
  def extract(document: Document, source: String, sourcePath: String, headingLines: Vector[Int],
    headings: Vector[LexiDoxHeading] = Vector.empty): Either[String, Vector[Section]] = {
    val starts = _line_starts(source)
    val sections = document.body.contents.collect { case section: DoxSection => section }.toVector
    val anchored = headings.size == sections.size && sections.zip(headings).forall { case (section, heading) =>
      section.titleName == heading.name
    }
    val lines = if (anchored && headings.nonEmpty) headings.map(_.line)
      else sections.flatMap(_.location.flatMap(_.line))
    if (lines.size != sections.size) Left("A body section has no matching parser source line")
    else {
      val boundaries = (headingLines ++ lines).distinct.sorted
      val invalid = boundaries.exists(x => x < 1 || x > starts.size)
      if (invalid) Left("A parser section boundary is outside the source")
      else Right(sections.zip(lines).map { case (section, line) =>
        val endline = boundaries.find(_ > line).getOrElse(starts.size + 1)
        val begin = if (line < starts.size) starts(line) else source.length
        val end = if (endline <= starts.size) starts(endline - 1) else source.length
        val endposition = if (endline <= starts.size) Position(endline, 1) else _end_position(source, starts)
        val heading = section.titleName
        val standard = LexiDoxValidation.canonicalSection(heading)
        Section(standard.fold("free")(_ => "standard"), standard.getOrElse(heading), heading,
          Content(source.substring(begin, end), section.contents.map(_.toPlainText).mkString),
          Span(sourcePath, Position(line, 1), endposition))
      })
    }
  }

  private def _line_starts(source: String): Vector[Int] = {
    val result = Vector.newBuilder[Int]
    result += 0
    var index = 0
    while (index < source.length) {
      val c = source.charAt(index)
      if (c == '\r') {
        index += 1
        if (index < source.length && source.charAt(index) == '\n') index += 1
        result += index
      } else if (c == '\n') {
        index += 1
        result += index
      } else index += 1
    }
    result.result()
  }

  private def _end_position(source: String, starts: Vector[Int]): Position = {
    val last = starts.last
    Position(starts.size, source.codePointCount(last, source.length) + 1)
  }
}
