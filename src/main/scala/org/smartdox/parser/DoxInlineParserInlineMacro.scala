package org.smartdox.parser

import org.smartdox.{Dox, Inline, InlineMacro, NumberedReference}

/*
 * @since   Sep.  8, 2026
 * @version Sep.  8, 2026
 * @author  ASAMI, Tomoharu
 */
private[parser] object DoxInlineParserInlineMacro {
  private val _full_input_macro_regex = """^([A-Za-z][A-Za-z0-9_-]*):\[(.*)\]$""".r

  def parse(config: DoxInlineParser.Config, in: String): Option[Dox] =
    in match {
      case _full_input_macro_regex(name, contents) if config._accept_inline_macro(name) =>
        Some(create(config, name, contents))
      case _ => None
    }

  def splitName(p: Vector[Char]): (Option[String], String) = {
    val text = p.mkString
    if (text.endsWith("xref") && _is_reference_boundary(text.dropRight(4)))
      return (Option(text.dropRight(4)).filter(_.nonEmpty), "xref")
    val index = text.lastIndexWhere(ch => !Character.isLetterOrDigit(ch) && ch != '_' && ch != '-')
    val name = text.drop(index + 1)
    val prefix = if (index < 0) None else Some(text.take(index + 1))
    if (_is_name(name))
      prefix -> name
    else
      None -> ""
  }

  def create(config: DoxInlineParser.Config, name: String, contents: String): Inline =
    name match {
      case "xref" if config._accept_inline_macro(name) => NumberedReference(contents, location = config.location)
      case "site" => DoxInlineParserSiteLink.create(contents, config.location)
      case _ => Dox.attachLocation(InlineMacro(name, contents), config.location).asInstanceOf[Inline]
    }

  private def _is_reference_boundary(prefix: String): Boolean =
    prefix.lastOption.forall { ch =>
      ch > 127 || !(ch.isLetterOrDigit || ch == '_' || ch == '-')
    }

  private def _is_name(p: String): Boolean =
    p.nonEmpty && p.head.isLetter && p.forall(ch => Character.isLetterOrDigit(ch) || ch == '_' || ch == '-')
}
