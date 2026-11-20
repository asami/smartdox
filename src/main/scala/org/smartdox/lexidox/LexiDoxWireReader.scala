package org.smartdox.lexidox

import io.circe.{Decoder, DecodingFailure, HCursor, Json}
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Strict structural reader for the v1 envelope, retaining optional extensions. */
private[lexidox] object LexiDoxWireReader {
  private def _failure[A](cursor: HCursor, message: String): Decoder.Result[A] =
    Left(DecodingFailure(message, cursor.history))

  private def _extensions(cursor: HCursor, names: Set[String]): Vector[(String, Json)] =
    cursor.value.asObject.toVector.flatMap(_.toVector).filterNot(x => names(x._1))

  private def _optional[A: Decoder](cursor: HCursor, name: String): Decoder.Result[Option[A]] =
    cursor.downField(name).focus match {
      case None => Right(None)
      case Some(value) if value.isNull => _failure(cursor, "Null optional member: " + name)
      case Some(_) => cursor.get[A](name).map(Some(_))
    }

  private implicit val _position: Decoder[Position] = Decoder.instance { c =>
    for {
      line <- c.get[Int]("line")
      column <- c.get[Int]("column")
      result <- if (line > 0 && column > 0) Right(Position(line, column)) else _failure(c, "Invalid position")
    } yield result
  }
  private implicit val _span: Decoder[Span] = Decoder.instance { c =>
    for { source <- c.get[String]("source"); start <- c.get[Position]("start"); end <- c.get[Position]("end") }
      yield Span(source, start, end)
  }
  private implicit val _space: Decoder[Space] = Decoder.instance { c =>
    for { id <- c.get[String]("id"); iri <- c.get[String]("iri") } yield Space(id, iri)
  }
  private implicit val _label: Decoder[Label] = Decoder.instance { c =>
    for {
      text <- c.get[String]("text")
      language <- _optional[String](c, "language")
      result <- if (text.nonEmpty) Right(Label(text, language)) else _failure(c, "Empty label")
    } yield result
  }
  private implicit val _content: Decoder[Content] = Decoder.instance { c =>
    for {
      format <- c.get[String]("format")
      _ <- if (format == "smartdox-source/1") Right(()) else _failure(c, "Unsupported content format")
      source <- c.get[String]("source")
      text <- c.get[String]("text")
    } yield Content(source, text)
  }
  private implicit val _section: Decoder[Section] = Decoder.instance { c =>
    for {
      kind <- c.get[String]("kind")
      _ <- if (kind == "standard" || kind == "free") Right(()) else _failure(c, "Invalid section kind")
      name <- c.get[String]("name")
      original <- c.get[String]("original_heading")
      content <- c.get[Content]("content")
      span <- c.get[Span]("span")
    } yield Section(kind, name, original, content, span)
  }
  private implicit lazy val _property: Decoder[Property] = Decoder.instance { c =>
    for { name <- c.get[String]("name"); values <- c.get[Vector[Value]]("values") } yield Property(name, values)
  }
  private implicit lazy val _value: Decoder[Value] = Decoder.instance { c =>
    c.get[String]("kind").flatMap {
      case "string" => c.get[String]("value").map(StringValue)
      case "number" => c.get[BigDecimal]("value").map(NumberValue)
      case "boolean" => c.get[Boolean]("value").map(BooleanValue)
      case "null" => c.get[Json]("value").flatMap(x => if (x.isNull) Right(NullValue) else _failure(c, "Invalid null value"))
      case "array" => c.get[Vector[Value]]("value").map(ArrayValue)
      case "object" => c.get[Vector[Property]]("value").map(ObjectValue)
      case _ => _failure(c, "Unknown property value kind")
    }
  }
  private implicit val _page: Decoder[Page] = Decoder.instance { c =>
    for {
      profile <- c.get[String]("profile")
      _ <- if (profile == "simplemodeling-v1") Right(()) else _failure(c, "Unknown or missing profile")
      space <- c.get[String]("space")
      spaceiri <- c.get[String]("space_iri")
      term <- c.get[String]("term_iri")
      concept <- c.get[String]("concept_iri")
      page <- c.get[String]("page_iri")
      source <- c.get[String]("source_document_iri")
      titles <- c.get[Vector[Label]]("titles")
      _ <- if (titles.nonEmpty) Right(()) else _failure(c, "Page requires a title")
      aliases <- c.get[Vector[Label]]("aliases")
      concepttype <- _optional[String](c, "concept_type")
      form <- _optional[String](c, "knowledge_form")
      sections <- c.get[Vector[Section]]("sections")
      metadata <- c.get[Vector[Property]]("metadata")
    } yield Page(profile, space, spaceiri, term, concept, page, source, titles, aliases, concepttype, form,
      sections, metadata, _extensions(c, Set("profile", "space", "space_iri", "term_iri", "concept_iri", "page_iri",
        "source_document_iri", "titles", "aliases", "concept_type", "knowledge_form", "sections", "metadata")))
  }
  private implicit val _candidate: Decoder[Candidate] = Decoder.instance { c =>
    for { space <- c.get[String]("space"); term <- c.get[String]("term_iri"); concept <- c.get[String]("concept_iri"); page <- c.get[String]("page_iri") }
      yield Candidate(space, term, concept, page)
  }
  private implicit val _diagnostic: Decoder[Diagnostic] = Decoder.instance { c =>
    for {
      code <- c.get[String]("code"); severity <- c.get[String]("severity"); message <- c.get[String]("message")
      span <- _optional[Span](c, "span"); value <- _optional[String](c, "value")
      related <- c.get[Vector[Span]]("related"); candidates <- c.get[Vector[Candidate]]("candidates")
    } yield Diagnostic(code, severity, message, span, value, related, candidates)
  }
  private implicit val _scope: Decoder[Scope] = Decoder.instance { c =>
    c.get[String]("kind").flatMap {
      case "all" => Right(AllSpaces)
      case "space" => c.get[String]("space").map(SpaceScope)
      case _ => _failure(c, "Invalid scope")
    }
  }
  private implicit val _resolution: Decoder[Resolution] = Decoder.instance { c =>
    c.get[String]("status").flatMap {
      case "resolved" => _candidate(c).map(Resolved)
      case "failed" => c.get[Vector[Int]]("diagnostic_indexes").flatMap { indexes =>
        if (indexes.nonEmpty && indexes.forall(_ >= 0)) Right(Failed(indexes)) else _failure(c, "Invalid diagnostic indexes")
      }
      case _ => _failure(c, "Invalid resolution")
    }
  }
  private implicit val _reference: Decoder[Reference] = Decoder.instance { c =>
    for { label <- c.get[String]("label"); span <- c.get[Span]("span"); scope <- c.get[Scope]("scope"); resolution <- c.get[Resolution]("resolution") }
      yield Reference(label, span, scope, resolution)
  }
  private val _envelope: Decoder[Envelope] = Decoder.instance { c =>
    for {
      schema <- c.get[String]("schema")
      _ <- if (schema == "lexidox-knowledge/1") Right(()) else _failure(c, "Unsupported LexiDox schema: " + schema)
      spaces <- c.get[Vector[Space]]("spaces")
      pages <- c.get[Vector[Page]]("pages")
      references <- c.get[Vector[Reference]]("references")
      diagnostics <- c.get[Vector[Diagnostic]]("diagnostics")
      _ <- if (references.forall {
        case Reference(_, _, _, Failed(indexes)) => indexes.forall(_ < diagnostics.size)
        case _ => true
      }) Right(()) else _failure(c, "Diagnostic index outside envelope")
    } yield Envelope(spaces, pages, references, diagnostics,
      _extensions(c, Set("schema", "spaces", "pages", "references", "diagnostics")))
  }

  def read(source: String): Either[String, Envelope] =
    io.circe.jawn.JawnParser(allowDuplicateKeys = false).parse(source).left.map(_.message).
      flatMap(json => _envelope.decodeJson(json).left.map(_.message).map { envelope =>
        val baseline = LexiDoxWire._canonical(envelope)
        if (baseline == json) envelope else envelope.copy(wireSnapshot = Some(baseline -> json))
      })
}
