package org.smartdox.lexidox

import scala.util.Try
import org.goldenport.parser.ParseLocation
import org.smartdox.{Document, Dox, Html5Inline}
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Project explicit parsed occurrences, using parser event locations. */
object LexiDoxReferences {
  def collect(path: String, document: Document): Either[String, Vector[ReferenceInput]] = {
    val metadata = document.head.metadata
    val source = metadata.lexidoxSource.map(_.source).getOrElse("")
    val lines = source.split("\\r\\n|\\n|\\r", -1).toVector
    val space = metadata.properties.flatMap(x => Try(x.getString("lexidox.space")).toOption)
    def _position_(location: ParseLocation): Option[Position] = for {
      line <- location.line
      column <- location.offset
      text <- lines.lift(line - 1)
      if column >= 1 && column <= text.length + 1
    } yield Position(line, text.codePointCount(0, column - 1) + 1)
    def _nodes_(dox: Dox): Vector[Html5Inline] = dox match {
      case reference: Html5Inline if reference.name == "lexiref" =>
        Vector(reference) ++ reference.elements.toVector.flatMap(_nodes_)
      case other => other.elements.toVector.flatMap(_nodes_)
    }
    val nodes = _nodes_(document)
    val events = metadata.lexidoxSource.toVector.flatMap(_.occurrences).sortBy { occurrence =>
      (occurrence.start.flatMap(_.line).getOrElse(Int.MaxValue),
       occurrence.start.flatMap(_.offset).getOrElse(Int.MaxValue))
    }
    if (nodes.size != events.size)
      Left("Lexical reference nodes and source events do not correspond: " + path)
    else {
      val references = nodes.zip(events).map { case (reference, event) =>
        val positions = for {
          start <- event.start.flatMap(_position_)
          if reference.attributes.get("term") == event.term && reference.attributes.get("space") == event.space
          end <- event.end.flatMap(_position_)
        } yield Span(path, start, end)
        positions.map(span => ReferenceInput(event.term.getOrElse(""), span, event.space, space,
          Some(reference.toPlainText)))
      }
      if (references.forall(_.nonEmpty)) Right(references.flatten)
      else Left("A lexical reference does not match a complete parser source span: " + path)
    }
  }
}
