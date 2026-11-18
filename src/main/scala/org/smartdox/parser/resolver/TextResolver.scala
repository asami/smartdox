package org.smartdox.parser.resolver

import org.goldenport.context.Consequence
import org.goldenport.io.{FileTextResolver, ResourceLocator, UriResourceLocator}
import org.goldenport.util.StringUtils
import org.smartdox._
import org.smartdox.parser.DoxResolver
import org.smartdox.parser.Dox2Parser

/*
 * @since   Oct. 24, 2025
 * @version Oct. 24, 2025
 * @author  ASAMI, Tomoharu
 */
class TextResolver(
  context: DoxResolver.Context
) extends DoxResolver.Provider {
  private def _parse_context = context.parseContext

  def resolve(path: String): Consequence[Dox] = {
    val ctx = context.fileTextResolverContext
    val resolver = new FileTextResolver(ctx)
    for {
      located <- resolver.fileResolver.resolveWithLocator(path)
      raw <- Consequence(located._2.toText(ctx.fileResolverContext.encoding))
      text <- resolver.textResolver.resolve(raw)
      dox <- _parse(path, text, located._1)
    } yield dox
  }

  private def _parse(path: String, s: String, locator: ResourceLocator): Consequence[Dox] =
    StringUtils.getSuffix(path) match {
      case Some(suffix) => suffix match {
        case "dox" => _parse_dox(s, locator)
        case m => _parse_source(path, m, s)
      }
      case None => _parse_text(s)
    }

  private def _parse_dox(s: String, locator: ResourceLocator): Consequence[Dox] = {
    val source = locator match {
      case m: UriResourceLocator => Some(m.uri)
      case m => m.getFile.map(_.toURI).orElse(m.getUrl.map(_.toURI))
    }
    val context = _parse_context.copy(config = _parse_context.config.copy(file = source))
    val parser = new Dox2Parser(context)
    for {
      a <- Consequence.from(parser.apply(s))
      r <- _adjust_dox(a)
    } yield r
  }

  private def _adjust_dox(p: Dox): Consequence[Dox] = Consequence {
    p match {
      case m: Document => m.head.title match {
        case Some(s) => Section(s, m.body.contents)
        case None => m.body.toContent
      }
      case m => m
    }
  }

  private def _parse_source(path: String, suffix: String, s: String): Consequence[Dox] = {
    val kind = suffix
    val caption = StringUtils.pathLastComponent(path)
    Consequence.success(Program.create(s, Some(kind), Some(caption)))
  }

  private def _parse_text(s: String): Consequence[Dox] =
    Consequence.success(Text(s))
}
