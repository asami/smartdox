package org.smartdox.lexidox

import java.util.{IllformedLocaleException, Locale}
import LexiDoxModel._

/** Presentation selectors are semantic keys into a page's existing labels. */
object LexiDoxPresentation {
  final case class Selector(collection: String, language: String, text: String, span: Span)
  final case class Preference(documentLanguage: String, label: Selector, span: Span)
  final case class Presentation(version: Int, original: Selector, role: String, span: Span,
    canonical: Vector[Selector] = Vector.empty, establishedJapanese: Option[Selector] = None,
    preferences: Vector[Preference] = Vector.empty, canonicalPresent: Boolean = false,
    preferencesPresent: Boolean = false)

  def validLanguage(language: String): Boolean = {
    if (language.isEmpty || language.contains("_")) false
    else try {
      new Locale.Builder().setLanguageTag(language).build()
      true
    } catch {
      case _: IllformedLocaleException => false
    }
  }

  def bind(page: Page, selector: Selector): Option[Label] = {
    val labels = selector.collection match {
      case "titles" => page.titles
      case "aliases" => page.aliases
      case _ => Vector.empty
    }
    val matches = labels.filter(x => x.text == selector.text &&
      x.language.exists(_.equalsIgnoreCase(selector.language)))
    if (validLanguage(selector.language) && selector.text.nonEmpty && matches.size == 1) matches.headOption
    else None
  }

  /** Select only after the baseline resolver has selected a page. */
  def select(page: Page, presentation: Presentation, profile: Option[String], documentLanguage: String): Option[Label] = {
    val preference = presentation.preferences.find(_.documentLanguage.equalsIgnoreCase(documentLanguage)).map(_.label)
    val canonical = presentation.canonical.find(_.language.equalsIgnoreCase(documentLanguage))
    val japanese = presentation.canonical.find(_.language.equalsIgnoreCase("ja"))
    val effective = profile.orElse(if (presentation.role == "named-pattern") Some("original") else None)
    val candidates = effective match {
      case Some("original") => Vector(Some(presentation.original), preference, canonical)
      case Some("established-japanese") => Vector(presentation.establishedJapanese, Some(presentation.original), preference, canonical)
      case Some("japanese") => Vector(japanese, preference, Some(presentation.original), canonical)
      case _ => Vector.empty
    }
    candidates.flatten.iterator.map(bind(page, _)).collectFirst { case Some(label) => label }
  }
  /** Validate source metadata against the labels already emitted by the baseline adapter. */
  def parse(page: Page, declarations: Vector[LexiDoxOrderedProperties.Declaration], firstLine: Int,
    path: String): (Option[Presentation], Vector[Diagnostic]) = {
    import LexiDoxOrderedProperties.{Declaration, PresentationDeclaration}
    val roots = declarations.filter(_.name == "presentation")
    def _root_span_(item: Declaration): Span = Span(path,
      Position(item.keyStart.line + firstLine - 1, item.keyStart.column),
      Position(item.keyEnd.line + firstLine - 1, item.keyEnd.column))
    def _key_span_(item: PresentationDeclaration): Span = Span(path, item.keyStart, item.keyEnd)
    def _value_span_(item: PresentationDeclaration): Span = Span(path, item.valueStart, item.valueEnd)
    var errors = Vector.empty[Diagnostic]
    def _error_(code: String, message: String, span: Span, value: String, related: Vector[Span] = Vector.empty): Unit =
      errors = errors :+ Diagnostic(code, "error", message, Some(span), Some(value), related)
    // Preserve the authored path before Config merges dotted and object declarations.
    val authored = declarations.filter(x => x.name == "presentation" || x.name.startsWith("presentation."))
    var paths = Vector.empty[(String, Span, Boolean)]
    def _collect_(items: Vector[PresentationDeclaration], prefix: String, dotted: Boolean): Unit =
      items.zipWithIndex.foreach { case (item, index) =>
        val segment = if (item.name.isEmpty) "[" + index + "]" else item.name
        val name = if (prefix.isEmpty) segment else prefix + "." + segment
        val isdotted = dotted || item.name.contains(".")
        if (item.name.nonEmpty) paths = paths :+ ((name, _key_span_(item), isdotted))
        _collect_(item.children, name, isdotted)
      }
    authored.foreach { item =>
      if (item.name == "presentation")
        LexiDoxOrderedProperties.presentationDeclarations(item, firstLine).foreach(_collect_(_, "", false))
      else paths = paths :+ ((item.name.stripPrefix("presentation."), _root_span_(item), true))
    }
    paths.zipWithIndex.foreach { case ((name, span, dotted), index) =>
      val prior = paths.take(index).find(x => x._1 == name && (dotted || x._3))
      prior.foreach(first => _error_("LEX_PRESENTATION_DUPLICATE", "Duplicate presentation member", span,
        name.split("\\.").last, Vector(first._2)))
      if (dotted && prior.isEmpty && !paths.drop(index + 1).exists(x => x._1 == name))
        _error_("LEX_PRESENTATION_METADATA", "Dotted presentation member is not supported", span, name)
    }
    if (roots.isEmpty) return (None, errors)
    roots.drop(1).foreach(item => _error_("LEX_PRESENTATION_DUPLICATE", "Duplicate presentation declaration",
      _root_span_(item), "presentation", Vector(_root_span_(roots.head))))
    val root = roots.head
    val rootspan = _root_span_(root)
    val nodes = LexiDoxOrderedProperties.presentationDeclarations(root, firstLine)
    if (!root.value.trim.startsWith("{") || nodes.isEmpty) {
      _error_("LEX_PRESENTATION_METADATA", "Presentation must be an object", rootspan, "presentation")
      return (None, errors)
    }
    def _check_(items: Vector[PresentationDeclaration], allowed: Set[String]): Unit = {
      items.zipWithIndex.foreach { case (item, index) =>
        items.take(index).find(_.name == item.name).foreach(first =>
          _error_("LEX_PRESENTATION_DUPLICATE", "Duplicate presentation member", _key_span_(item), item.name,
            Vector(_key_span_(first))))
        if (!allowed(item.name) && !item.name.contains(".")) _error_("LEX_PRESENTATION_METADATA", "Unknown presentation member", _key_span_(item), item.name)
      }
    }
    def _member_(items: Vector[PresentationDeclaration], name: String, required: Boolean, span: Span): Option[PresentationDeclaration] = {
      val result = items.find(_.name == name)
      if (result.isEmpty && required) _error_("LEX_PRESENTATION_METADATA", "Missing presentation member", span, name)
      result
    }
    def _string_(item: PresentationDeclaration): Option[String] =
      scala.util.Try(com.typesafe.config.ConfigFactory.parseString("v = " + item.value).root().get("v")).toOption.flatMap { value =>
        if (value.valueType() == com.typesafe.config.ConfigValueType.STRING) Some(value.unwrapped().toString) else None
      }
    def _field_string_(items: Vector[PresentationDeclaration], name: String, span: Span): Option[String] =
      _member_(items, name, true, span).flatMap { item =>
        val result = _string_(item).filter(_.nonEmpty)
        if (result.isEmpty) _error_("LEX_PRESENTATION_METADATA", "Expected a nonempty string", _value_span_(item), name)
        result
      }
    def _selector_(item: PresentationDeclaration, code: String): Option[Selector] = {
      if (!item.value.trim.startsWith("{")) {
        _error_("LEX_PRESENTATION_METADATA", "Selector must be an object", _value_span_(item), item.name)
        None
      } else {
        val fields = item.children
        val span = _value_span_(item)
        _check_(fields, Set("collection", "language", "text"))
        val collection = _field_string_(fields, "collection", rootspan)
        val language = _field_string_(fields, "language", rootspan)
        val text = _field_string_(fields, "text", rootspan)
        collection.filterNot(x => x == "titles" || x == "aliases").foreach(x =>
          _error_("LEX_PRESENTATION_METADATA", "Invalid collection", _value_span_(fields.find(_.name == "collection").get), x))
        language.filterNot(validLanguage).foreach(x => _error_("LEX_PRESENTATION_METADATA", "Invalid language tag",
          _value_span_(fields.find(_.name == "language").get), x))
        val result = for { a <- collection; b <- language; c <- text } yield Selector(a, b, c, span)
        result.filter(x => (x.collection == "titles" || x.collection == "aliases") && validLanguage(x.language)).foreach { selector =>
          if (bind(page, selector).isEmpty) _error_(code, "Selector does not identify exactly one label", span, selector.text)
        }
        result
      }
    }
    val fields = nodes.get
    _check_(fields, Set("version", "original", "role", "canonical", "established_japanese", "preferences"))
    val version = _member_(fields, "version", true, rootspan).flatMap { item =>
      val value = scala.util.Try(com.typesafe.config.ConfigFactory.parseString("v = " + item.value).root().get("v")).toOption
      val result = value.filter(_.valueType() == com.typesafe.config.ConfigValueType.NUMBER).flatMap(x =>
        scala.util.Try(BigDecimal(x.unwrapped().toString)).toOption.filter(x => x.isWhole && x.isValidInt).map(_.toInt))
      if (result.isEmpty) _error_("LEX_PRESENTATION_METADATA", "Presentation version must be an integer", _value_span_(item), item.value)
      else if (!result.contains(1)) _error_("LEX_PRESENTATION_VERSION", "Unsupported presentation version", _value_span_(item), item.value)
      result
    }
    val role = _field_string_(fields, "role", rootspan)
    role.filterNot(x => x == "ordinary-term" || x == "named-pattern").foreach(x =>
      _error_("LEX_PRESENTATION_METADATA", "Invalid presentation role", _value_span_(fields.find(_.name == "role").get), x))
    val original = _member_(fields, "original", true, rootspan).flatMap(_selector_(_, "LEX_PRESENTATION_LABEL"))
    def _array_(name: String): Vector[PresentationDeclaration] = _member_(fields, name, false, rootspan).toVector.flatMap { item =>
      if (!item.value.trim.startsWith("[")) {
        _error_("LEX_PRESENTATION_METADATA", "Expected an array", _value_span_(item), name)
        Vector.empty
      } else item.children
    }
    val canonical = _array_("canonical").flatMap(_selector_(_, "LEX_PRESENTATION_LABEL"))
    canonical.zipWithIndex.foreach { case (item, index) =>
      canonical.take(index).find(_.language.equalsIgnoreCase(item.language)).foreach(first =>
        _error_("LEX_PRESENTATION_DUPLICATE", "Duplicate canonical language", item.span, item.language, Vector(first.span)))
    }
    val established = _member_(fields, "established_japanese", false, rootspan).flatMap(_selector_(_, "LEX_PRESENTATION_LABEL"))
    established.filterNot(_.language.split("-").head.equalsIgnoreCase("ja")).foreach(item =>
      _error_("LEX_PRESENTATION_LABEL", "Established label must be Japanese", item.span, item.language))
    val preferences = _array_("preferences").flatMap { item =>
      if (!item.value.trim.startsWith("{")) {
        _error_("LEX_PRESENTATION_METADATA", "Preference must be an object", _value_span_(item), "preferences")
        None
      } else {
        val span = _value_span_(item)
        _check_(item.children, Set("document_language", "label"))
        val language = _field_string_(item.children, "document_language", rootspan)
        language.filterNot(validLanguage).foreach(x => _error_("LEX_PRESENTATION_METADATA", "Invalid document language",
          _value_span_(item.children.find(_.name == "document_language").get), x))
        val label = _member_(item.children, "label", true, rootspan).flatMap(_selector_(_, "LEX_PRESENTATION_PREFERENCE"))
        for { a <- language; b <- label } yield Preference(a, b, span)
      }
    }
    preferences.zipWithIndex.foreach { case (item, index) =>
      preferences.take(index).find(_.documentLanguage.equalsIgnoreCase(item.documentLanguage)).foreach(first =>
        _error_("LEX_PRESENTATION_DUPLICATE", "Duplicate preference language", item.span, item.documentLanguage, Vector(first.span)))
    }
    val result = for { v <- version; o <- original; r <- role } yield Presentation(v, o, r, rootspan, canonical, established, preferences,
      fields.exists(_.name == "canonical"), fields.exists(_.name == "preferences"))
    val latererrors = roots.drop(1).flatMap(item => parse(page, Vector(item), firstLine, path)._2)
    errors = errors ++ latererrors
    (if (errors.isEmpty) result else None, errors)
  }

}
