package org.smartdox.transformers

import scalaz._, Scalaz._
import java.net.URI
import scala.util.parsing.input.Reader
import scala.util.parsing.combinator.Parsers
import scala.collection.mutable.ArrayBuffer
import io.circe.syntax._
import org.w3c.dom.{Node, Element, Comment}
import org.w3c.dom.{Text => DomText}
import org.goldenport.RAISE
import org.goldenport.xml.{XmlAttributes, XmlAttribute}
import org.goldenport.xml.dom.DomFactory
import org.goldenport.value._
import org.goldenport.hocon.HoconUtils
import org.goldenport.util.ListUtils
import org.goldenport.util.StringUtils
import org.goldenport.util.AnyUtils
import org.goldenport.i18n.LocaleUtils
import java.util.Locale
import org.smartdox._
import Dox._
import org.smartdox.generator.Context
import org.smartdox.semanticweb.{RdfTermDisplay, TermPresentation}
import org.smartdox.transformer._
import org.smartdox.metadata.web.JsonLd
import org.smartdox.references.{NumberedReferenceIndex, NumberedTarget, NumberedTargetKind}
import org.smartdox.diagnostics.{RenderingDiagnosticStage, StructuredRenderingDiagnostic, StructuredRenderingDiagnosticException}

/*
 * @since   Nov.  3, 2020
 *  version Nov. 29, 2020
 *  version Dec. 27, 2020
 *  version Jan. 17, 2021
 *  version Feb.  8, 2021
 *  version Apr. 29, 2025
 *  version Jul.  3, 2025
 *  version Aug.  5, 2025
 *  version Oct. 26, 2025
 *  version Apr. 16, 2026
 *  version Jun.  3, 2026
 *  version Aug. 20, 2026
 * @version Nov.  6, 2026
 * @author  ASAMI, Tomoharu
 */
class Dox2DomHtmlTransformer(
  context: Context,
  rule: Dox2DomHtmlTransformer.Rule
) extends DoxTransformer {
  type Out = Node

  private lazy val _rule_context = new Dox2DomHtmlTransformer.Rule.Context(this)
  private[transformers] val _factory = DomFactory.createHtml()
  private val _newline = "\n" // TODO
  private val _base_section_header = rule.sectionBaseNumber getOrElse 1 // H1
  private var _section_depth = 0
  private var _rdf_term_projection = RdfTermDisplay.Projection.empty
  private var _numbered_index = NumberedReferenceIndex(Vector.empty, Vector.empty)
  private var _anchor_nodes = Vector.empty[Dox]
  private var _anchor_prefix = "dox-ref-"
  private var _excluded_content = false
  private var _term_code = false

  def doxOut(p: Dox) = p match {
    case m: Document => documentOut(m)
    case m: Div => divOut(m)
    case m => RAISE.notImplementedYetDefect
  }

  def documentOut(d: Document) = {
    // println(s"Dox2DomHtmlTransform#documentOut: $d")
    val selected = context.targetI18NContextOption.map { i18n =>
      val treecontext = context.doxContext.withI18NContext(i18n)
      Dox.transformDocument(d, new LanguageFilterTransformer(treecontext))
    }.getOrElse(d)
    _numbered_index = NumberedReferenceIndex.build(selected) match {
      case Right(index) => index
      case Left(diagnostics) => throw new StructuredRenderingDiagnosticException(diagnostics.head)
    }
    rule.termPresentation.foreach(options => TermPresentation.validate(selected, options))
    _prepare_anchors(selected)
    _rdf_term_projection = RdfTermDisplay.project(selected, context.targetI18NContext.locale, rule.termRegistry)
    val doc = _factory.document
    val title = _title_inline(selected.head)
    val h = headOut(selected.head)
    val b = bodyOut(selected.body, title)
    val root = _factory.element("html")
    root.appendChild(h)
    root.appendChild(b)
    doc.appendChild(root)
    // println(s"Dox2DomHtmlTransform#documentOut: ${org.goldenport.xml.dom.DomUtils.toString(doc)}")
    doc
  }

  def headOut(p: Head): Out = {
    val xs1 = Vector(
      _head_title(p),
      _head_author(p),
      _head_date(p),
      _head_css(p)
    ).flatten ++ _head_styles(p)
    val properties = p.metadata.toFlattenVector.map { // HoconUtils.toFlattenVector(p.properties).map {
      case (k, v) =>
        val attrs = Map("name" -> k, "content" -> AnyUtils.toPrint(v))
        create_element("meta", attrs)
    }
    val xs2 = xs1 ++ properties
    val xs3 = xs2 ++ _json_ld(p)
    val xs = xs3
    create_element("head", p.attributes, xs)
  }

  private def _head_title(p: Head): Option[Element] =
    _title_inline(p).map(create_element("title", _))

  private def _head_author(p: Head): Option[Element] =
    _get_inline(p.author).map(create_element("author", _))

  private def _head_date(p: Head): Option[Element] =
    _get_inline(p.date).map(create_element("date", _))

  private def _head_css(p: Head): Option[Element] =
    p.css.orElse {
      if (p.csslink.isEmpty && rule.isDefaultCssIfRequired)
        Some(Dox2DomHtmlTransformer.defaultCss)
      else
        None
    }.map { css =>
      val x = s"""${_newline}${css}${_newline}"""
      create_element("style", Map("type" -> "text/css"), create_comment(x))
    }

  private def _head_styles(p: Head): Option[Element] =
    p.csslink.map(style =>
      create_element("link", Map("rel" -> "stylesheet", "type" -> "text/css", "href" -> style))
    )

  private def _json_ld(p: Head): Option[Element] = {
    val locale = LocaleUtils.en
    val jsonld = JsonLd.createArticle(locale, p.metadata)
    val s = jsonld.asJson.spaces2
    val text = _factory.text(s)
    val a = create_element("script", Map("type" -> "application/ld+json"), text)
    Some(a)
  }

  def bodyOut(p: Body, title: Option[Node]): Out = {
    val previous = _excluded_content
    _excluded_content = previous || _is_excluded(p)
    try _body_out(p, title) finally _excluded_content = previous
  }

  private def _body_out(p: Body, title: Option[Node]): Out = {
    val t = title.map { x =>
      _count_up
      val level = _calc_h_level
      val tag = s"h${level}"
      create_element(tag, x)
    }
    val attrs = p.attributeMap
    val children = _children(p)
    val xs = _term_controls.toVector ++ t.toVector ++ _contents_navigation(p).toVector ++ children
    val article = create_element("article", xs)
    t.foreach { _ =>
      _count_down
    }
    create_element("body", attrs, List(article) ++ _term_script.toList)
  }

  def sectionOut(p: Section): Out = _section(p)

  def divOut(p: Div): Out = _block(p)

  def paragraphOut(p: Paragraph): Out = _block(p)

  def textOut(p: Text): Out = _inline(p)

  def boldOut(p: Bold): Out = _inline(p)

  def italicOut(p: Italic): Out = _inline(p)

  def underlineOut(p: Underline): Out = _inline(p)

  def codeOut(p: Code): Out = _inline(p)

  def preOut(p: Pre): Out = _inline(p)

  def ulOut(p: Ul): Out = RAISE.unsupportedOperationFault

  def olOut(p: Ol): Out = RAISE.unsupportedOperationFault

  def liOut(p: Li): Out = RAISE.unsupportedOperationFault

  def delOut(p: Del): Out = _inline(p)

  def hyperlinkOut(p: Hyperlink): Out = _hyperlink(p)

  def referenceImgOut(p: ReferenceImg): Out = _inline(p)

  def tableOut(p: Table): Out = RAISE.unsupportedOperationFault

  def spaceOut(p: Space): Out = RAISE.unsupportedOperationFault

  def dlOut(p: Dl): Out = RAISE.unsupportedOperationFault

  def dtOut(p: Dt): Out = RAISE.unsupportedOperationFault

  def ddOut(p: Dd): Out = RAISE.unsupportedOperationFault

  def fragmentOut(p: Fragment): Out = RAISE.unsupportedOperationFault

  def figureOut(p: Figure): Out = RAISE.unsupportedOperationFault

  def dotImgOut(p: DotImg): Out = RAISE.unsupportedOperationFault

  def ditaaImgOut(p: DitaaImg): Out = RAISE.unsupportedOperationFault

  protected final def create_element(name: String): Element =
    _factory.element(name)

  protected final def create_element(name: String, attrs: Map[String, String]): Element =
    _factory.element(name, attrs)

  protected final def create_element(name: String, attrs: Map[String, String], child: Node): Element =
    _factory.element(name, attrs, child)

  protected final def create_element(name: String, children: Seq[Node]): Element =
    _factory.element(name, Map.empty, children)

  protected final def create_element(name: String, attrs: Map[String, String], children: Seq[Node]): Element =
    _factory.element(name, attrs, children)

  protected final def create_element(name: String, node: Node): Element =
    _factory.element(name, node)

  protected final def create_comment(p: String): Comment = _factory.comment(p)

  private def _children(p: Dox): Seq[Node] = {
    p.elements.map(_dox)
  }

  private def _dox(p: Dox): Node = {
    val previous = _excluded_content
    val previouscode = _term_code
    _excluded_content = previous || _is_excluded(p)
    _term_code = previouscode || p.isInstanceOf[Code] || p.isInstanceOf[Program]
    try _convert_dox(p) finally { _excluded_content = previous; _term_code = previouscode }
  }

  private def _is_excluded(p: Dox): Boolean =
    p.attribute("hidden").isDefined || p.attribute("aria-hidden").contains("true") ||
      p.attribute("role").exists(x => x == "presentation" || x == "none")

  private def _convert_dox(p: Dox): Node = {
    import Dox2DomHtmlTransformer.Rule._
    rule.convert(_rule_context, p).map {
      case CompleteConversion(r) => r
      case ElementConversion(e) => _element(p, e)
      case AttributeOverwriteConversion(attrs) => _attributes_overwrite(p, attrs)
      case AttributeAppendConversion(attrs) => _attributes_append(p, attrs)
    }.getOrElse(_dox_node(p))
  }

  private def _element(p: Dox, elem: Element) = {
    for (x <- p.elements) {
      val n = _dox(x)
      elem.appendChild(n)
    }
    elem
  }

  private def _attributes_overwrite(p: Dox, attrs: XmlAttributes) = {
    val a = _dox_node(p)
    _factory.overwriteAttributes(a, attrs)
  }

  private def _attributes_append(p: Dox, attrs: XmlAttributes) = {
    val a = _dox_node(p)
    _factory.appendAttributes(a, attrs)
  }

  private def _dox_node(p: Dox): Node = p match {
    case EmptyDox => _factory.empty()
    case _: AppendixMarker => _factory.empty()
    case _: SectionLabelMarker => _factory.empty()
    case m: NumberedReference => _numbered_reference(m)
    case m: Fragment => _fragment(m)
    case m: Head => _head(m)
    case m: Body => _node(m)
    case m: Section => _section(m)
    case m: Table => _table(m)
    case m: Li => _node(m)
//    case m: Hyperlink => _hyperlink(m)
    case m: Figure => _figure(m)
    case m: DiagnosticBlock => _diagnostic_block(m)
    case m: org.smartdox.Error => _error(m)
    case m: Term => _term(m)
    case m: Dfn => _dfn(m)
    case m: Inline => _inline(m)
    case m: Block => _block(m)
  }

  private def _get_inline(ps: InlineContents): Option[Node] = ps match {
    case Nil => None
    case xs => Some(_inline(ps))
  }

  private def _title_inline(p: Head): Option[Node] = {
    val locale = context.targetI18NContext.locale
    val inlines = p.title.map(_.distillInline(locale)).getOrElse(p.titleDefault)
    _get_inline(inlines)
  }

  private def _inline(ps: InlineContents): Node = ps match {
    case Nil => _factory.empty()
    case x :: Nil => _inline(x)
    case xs => _factory.fragment(xs.map(_inline))
  }

  private def _inline(p: Inline): Node = p match {
    case m: Code if rule.termPresentation.isDefined =>
      val previous = _term_code
      _term_code = true
      try _node(m) finally _term_code = previous
    case m: Html5Inline if !_term_code && m.attribute(TermPresentation.markerAttribute).isDefined && rule.termPresentation.isDefined => _present_term(m)
    case m: Text => _factory.text(m.contents)
    case m: NumberedReference => _numbered_reference(m)
    case m: I18NFragment => _inline(m.distillInline(context.targetI18NContext.locale))
    case InlineMacro("site", target, _, _) => _site_link(target)
    case m => _node(p)
  }

  private def _present_term(p: Html5Inline): Node = {
    val options = rule.termPresentation.get
    val id = p.attribute(TermPresentation.markerAttribute).get
    val occurrence = options.occurrence(id).getOrElse(throw new IllegalArgumentException("unknown term marker: " + id))
    val label = occurrence.label(options.profile)
    val style = options.style(occurrence.role)
    val font = style.font match {
      case TermPresentation.Font.Inherit => ""
      case TermPresentation.Font.Serif => "font-family:serif;"
      case TermPresentation.Font.SansSerif => "font-family:sans-serif;"
      case TermPresentation.Font.Monospace => "font-family:monospace;"
    }
    val emphasis = occurrence.emphasis match {
      case TermPresentation.Emphasis.Normal => ""
      case TermPresentation.Emphasis.Bold => "font-weight:bold;"
      case TermPresentation.Emphasis.Italic => "font-style:italic;"
      case TermPresentation.Emphasis.BoldItalic => "font-weight:bold;font-style:italic;"
    }
    val css = font + emphasis + style.color.map(x => "color:" + x.css + ";").getOrElse("")
    val profiles = Vector(TermPresentation.Profile.Original, TermPresentation.Profile.EstablishedJapanese, TermPresentation.Profile.Japanese)
    val values = profiles.flatMap { profile =>
      val value = occurrence.label(profile)
      Vector(("data-label-" + profile.token) -> value.text, ("data-lang-" + profile.token) -> value.language)
    }.toMap
    val roleclass = occurrence.role match {
      case TermPresentation.Role.Ordinary => "smartdox-term-ordinary"
      case TermPresentation.Role.Named => "smartdox-term-named-pattern"
    }
    val attrs = values ++ Map("class" -> ("smartdox-term " + roleclass), TermPresentation.markerAttribute -> id, "data-term-id" -> occurrence.termId,
      "data-concept-id" -> occurrence.conceptId, "lang" -> label.language, "style" -> css) ++ occurrence.uri.map(x => "href" -> x.toASCIIString)
    _factory.element(if (occurrence.uri.isDefined) "a" else "span", attrs, _factory.text(label.text))
  }

  private def _term_controls: Option[Node] = rule.termPresentation.filter(_.editorEnabled).map { options =>
    val select = _factory.element("select")
    select.setAttribute("aria-label", "Term display profile")
    select.setAttribute("data-smartdox-term-control", "")
    Vector(TermPresentation.Profile.Original, TermPresentation.Profile.EstablishedJapanese, TermPresentation.Profile.Japanese).foreach { profile =>
      val option = _factory.element("option")
      option.setAttribute("value", profile.token)
      if (profile == options.profile) option.setAttribute("selected", "selected")
      option.appendChild(_factory.text(profile.token))
      select.appendChild(option)
    }
    select
  }

  private def _term_script: Option[Node] = rule.termPresentation.filter(_.editorEnabled).map { _ =>
    val script = _factory.element("script")
    script.appendChild(_factory.text("(function(){var s=document.querySelector('[data-smartdox-term-control]');if(!s)return;s.addEventListener('change',function(){document.querySelectorAll('.smartdox-term[data-label-original][data-label-established-japanese][data-label-japanese]').forEach(function(n){var p=s.value;n.textContent=n.getAttribute('data-label-'+p);n.lang=n.getAttribute('data-lang-'+p);});});})();"))
    script
  }

  private def _block(p: Block): Node = _node(p)

  private def _fragment(p: Fragment): Node = {
    val xs = p.contents.map(_dox)
    _factory.fragment(xs)
  }

  private def _head(p: Head): Node = {
    val attrs = p.attributeMap
    val children = p.elements.map(_dox)
    _factory.element("head", attrs, children)
  }

  private def _node(p: Dox): Node = {
    val previous = _excluded_content
    _excluded_content = previous || _is_excluded(p)
    try {
      p.getHtmlTag.map(tag =>
        _factory.element(tag, p.attributeMap, p.elements.map(_dox))
      ).getOrElse(RAISE.noReachDefect(s"$p"))
    } finally _excluded_content = previous
  }

  private def _section(p: Section): Node = {
    _count_up
    val h = _make_h(p)
    val tag = p.takeHtmlTag
    val attrs = p.attributeMap
    val cs = p.elements.map(_dox)
    val xs = h +: cs
    _count_down
    _with_anchor(p, _factory.element(tag, attrs, xs))
  }

  private def _hyperlink(p: Hyperlink): Node = {
    val href = p.href
    val contents = _inline(p.contents)
    val text = Dox.getText(p.contents)
    val attrs = List("href" -> href.toString)
    _factory.element("A", attrs, contents)
  }

  private def _term(p: Term): Node =
    _rdf_term_projection.reference(p).map { occurrence =>
      val attrs = occurrence.attributes ++ occurrence.href.map("href" -> _)
      _factory.element(occurrence.href.fold("span")(_ => "a"), attrs, _factory.text(occurrence.visibleText))
    }.getOrElse(_factory.element("span", p.attributeMap, p.contents.map(_dox)))

  private def _dfn(p: Dfn): Node =
    _rdf_term_projection.definition(p).map { occurrence =>
      _factory.element("dfn", p.attributeMap.toMap ++ occurrence.attributes, _factory.text(occurrence.visibleText))
    }.getOrElse(_factory.element("dfn", p.attributeMap, p.contents.map(_dox)))

  private def _site_link(target: String): Node = {
    val href = StringUtils.changeSuffix(target, "html")
    val attrs = List("href" -> href)
    _factory.element("A", attrs, _factory.text(target))
  }

  private def _figure(p: Figure): Node = {
    val attrs = p.img.attributeMap.toMap + ("src" -> p.img.src.toString) ++
      (p.img.alt orElse Dox.getText(p.caption.contents)).map("alt" -> _)
    val img = _factory.element("IMG", attrs)
    val caption = _factory.element(
      "FIGCAPTION",
      _caption_content(p, p.caption.contents)
    )
    _with_anchor(p, _factory.element("FIGURE", p.attributeMap.toMap, List(img, caption)))
  }

  private def _table(p: Table): Node = {
    val caption = _caption(p)
    val thead = _thead(p)
    val tfoot = _tfoot(p)
    val tbody = _tbody(p)
    val elements: List[Node] = List(caption, thead, tfoot).flatten :+ tbody
    _with_anchor(p, _factory.element("TABLE", p.attributeMap.toMap, elements))
  }

  private def _caption(p: Table): Option[Node] = {
    val a = p.caption.map(_.contents) orElse p.label.map(x => List(Dox.text(x)))
    a map { x =>
      _factory.element("CAPTION", _caption_content(p, x))
    }
  }

  private def _thead(p: Table): Option[Node] = p.head map { h =>
    val trs = h.records.map(_trh(p.width, _))
    _factory.element("THEAD", trs)
  }

  private def _tfoot(p: Table): Option[Node] = p.foot map { f =>
    val trs = f.records.map(_trh(p.width, _))
    _factory.element("TFOOT", trs)
  }

  private def _tbody(p: Table): Node = {
    val trs = p.body.records.map(_trd(p.width, _))
    _factory.element("TBODY", trs)
  }

  private def _trh(width: Int, p: TRecord): Node = _tr(width, "TH", p)

  private def _trd(width: Int, p: TRecord): Node = _tr(width, "TD", p)

  private def _tr(width: Int, tag: String, p: TRecord): Node = {
    val stubs = List.fill(width - p.length)(_factory.element(tag))
    val thds = p.fields.map(_thd) ++ stubs
    _factory.element("TR", thds)
  }

  private def _thd(p: TField): Node = p match {
    case m: TD => _factory.element("TD", p.contents.map(_dox))
    case m: TH => _factory.element("TH", p.contents.map(_dox))
  }

  private def _numbered_target(p: Dox): Option[NumberedTarget] =
    _numbered_index.targets.find(x => (x.node.asInstanceOf[AnyRef] eq p.asInstanceOf[AnyRef]) &&
      x.kind != NumberedTargetKind.Invalid && x.kind != NumberedTargetKind.Unnumbered)

  private def _prepare_anchors(document: Document): Unit = {
    def _walk_(node: Dox): Vector[Dox] = {
      if (_is_excluded(node)) Vector.empty else Vector(node) ++ node.elements.toVector.flatMap(_walk_)
    }
    def _all_nodes_(node: Dox): Vector[Dox] =
      Vector(node) ++ node.elements.toVector.flatMap(_all_nodes_)
    val nodes = _walk_(document.body)
    val reserved = _all_nodes_(document).flatMap(_.attribute("id")) ++ _numbered_index.targets.flatMap(_.label)
    var prefix = "dox-ref-"
    while (reserved.exists(_.startsWith(prefix))) prefix += "x"
    _anchor_prefix = prefix
    val sections = if (_numbered_index.targets.exists(_.kind == NumberedTargetKind.Appendix))
      nodes.collect { case x: Section => x } else Vector.empty
    val targets = _numbered_index.targets.filter(x => x.kind != NumberedTargetKind.Invalid &&
      x.kind != NumberedTargetKind.Unnumbered).map(_.node)
    _anchor_nodes = (sections ++ targets).foldLeft(Vector.empty[Dox]) { (result, node) =>
      if (result.exists(x => x.asInstanceOf[AnyRef] eq node.asInstanceOf[AnyRef])) result else result :+ node
    }
  }

  private def _anchor_id(p: Dox): Option[String] = {
    val index = _anchor_nodes.indexWhere(x => x.asInstanceOf[AnyRef] eq p.asInstanceOf[AnyRef])
    if (index < 0) None
    else {
      val label = _numbered_target(p).flatMap(_.label)
      val suffix = label.map(x => "l" + x.iterator.map(c => f"${c.toInt}%04x").mkString).
        getOrElse("u" + (index + 1).toString)
      Some(_anchor_prefix + suffix)
    }
  }

  private def _with_anchor(p: Dox, node: Node): Node = _anchor_id(p).map { id =>
    _factory.fragment(List(_factory.element("a", Map("id" -> id)), node))
  }.getOrElse(node)

  private def _contents_navigation(body: Body): Option[Node] = {
    if (!_numbered_index.targets.exists(_.kind == NumberedTargetKind.Appendix)) None
    else {
      def _sections_(nodes: List[Dox]): List[Section] = nodes.flatMap {
        case section: Section if _anchor_id(section).nonEmpty => List(section)
        case _: Section => Nil
        case fragment: Fragment => _sections_(fragment.contents)
        case _ => Nil
      }
      def _list_(sections: List[Section]): Node = _factory.element("ol", sections.map { section =>
        val prefix = _numbered_target(section).map(x => _display_number(x) +
          (if (x.kind == NumberedTargetKind.Appendix) ": " else " ")).getOrElse("")
        val title = prefix + Dox.toText(section.title)
        val link = _factory.element("a", Map("href" -> ("#" + _anchor_id(section).getOrElse(""))), _factory.text(title))
        val children = _sections_(section.contents)
        val items = if (children.isEmpty) List(link) else List(link, _list_(children))
        _factory.element("li", items)
      })
      val label = if (context.targetI18NContext.locale.getLanguage == "ja") "目次" else "Contents"
      Some(_factory.element("nav", Map("aria-label" -> label), List(_list_(_sections_(body.contents)))))
    }
  }

  private def _display_number(p: NumberedTarget): String = {
    val japanese = context.targetI18NContext.locale.getLanguage == "ja"
    p.kind match {
      case NumberedTargetKind.Figure => if (japanese) "図" + p.number else "Figure " + p.number
      case NumberedTargetKind.Table => if (japanese) "表" + p.number else "Table " + p.number
      case NumberedTargetKind.Appendix => if (japanese) "付録" + p.number else "Appendix " + p.number
      case _ => p.number
    }
  }

  private def _numbered_reference(p: NumberedReference): Node = {
    if (_excluded_content) return _factory.empty()
    val resolved = _numbered_index.references.find(x => x.reference.asInstanceOf[AnyRef] eq p.asInstanceOf[AnyRef])
    val target = resolved.map(_.target).flatMap(x => _anchor_id(x.node).map(id => (x, id)))
    target.map { case (numbered, id) =>
      _factory.element("a", Map("href" -> ("#" + id)), _factory.text(_display_number(numbered)))
    }.getOrElse {
      throw new StructuredRenderingDiagnosticException(StructuredRenderingDiagnostic(
        code = "document.reference.undefined", stage = RenderingDiagnosticStage.Parse,
        sourceIdentity = p.location.flatMap(_.uri).map(_.toString), line = p.location.flatMap(_.line),
        column = p.location.flatMap(_.offset), tokenContext = Some(p.target),
        cause = "reference-requires-document-context", terminal = true, retryable = false
      ))
    }
  }

  private def _caption_content(p: Dox, contents: List[Inline]): Node = {
    val prefix = rule.captionNumbering match {
      case Dox2HtmlTransformer.CaptionNumbering.Numbered =>
        _numbered_target(p).map(x => _display_number(x) + ": ").getOrElse("")
      case Dox2HtmlTransformer.CaptionNumbering.AuthoredOnly => ""
    }
    _factory.fragment(List(_factory.text(prefix), _inline(contents)))
  }

  private def _count_up {
    _section_depth = _section_depth + 1
  }

  private def _count_down {
    _section_depth = _section_depth - 1
  }

  private def _make_h(p: Section): Node = {
    val level = _calc_h_level
    val tag = s"h${level}"
    val prefix = _numbered_target(p).map(x => _display_number(x) + (if (x.kind == NumberedTargetKind.Appendix) ": " else " ")).getOrElse("")
    _factory.element(tag, _factory.fragment(List(_factory.text(prefix), _inline(p.title))))
  }

  private def _calc_h_level: Int = _section_depth + _base_section_header - 1

  private def _error(p: org.smartdox.Error): Node = {
    _factory.element("ERROR", p.message)
  }

  private def _diagnostic_block(p: DiagnosticBlock): Node = {
    val source = for {
      label <- p.sourceLabel
      value <- p.source
    } yield _factory.element("div", List(
      _factory.element("strong", label),
      _factory.element("pre", value)
    )
    )
    _factory.element("section",
      Map("class" -> "smartdox-diagnostic"),
      _factory.element("strong", p.title) +:
        _factory.element("p", p.message) +:
        source.toList
    )
  }
}

object Dox2DomHtmlTransformer {
  val defaultCss = """
h1 { border-bottom: 5px solid black; width: 80%; font-size: 2em }
h2 { border-bottom: 4.5px solid black; width: 60%; font-size: 1.5em }
h3 { border-bottom: 4px solid black; width: 40%; font-size: 1.4em }
h4 { border-bottom: 3.5px solid gray; width: 30%; font-size: 1.3em }
h5 { border-bottom: 3px solid darkgray; width: 20%; font-size: 1.2em }
h6 { border-bottom: 2.5px solid lightgray; width: 10%; font-size: 1.1em }
table { background: black; float: center }
thead { border: none }
tbody { border: none }
th { color: white; background: darkgray }
td { background: white; border: 1px }
pre.program { background: lightgray; border: 1px }
pre.console { color: white; background: black; border: 1px }
pre { background: lightgray; border: 1px }
"""

  case class Rule(
    sectionBaseNumber: Option[Int] = None,
    tacticses: Vector[Rule.Tactics] = Vector.empty,
    isDefaultCssIfRequired: Boolean = true,
    termRegistry: RdfTermDisplay.Registry = RdfTermDisplay.Registry.empty,
    termPresentation: Option[TermPresentation.Options] = None,
    captionNumbering: Dox2HtmlTransformer.CaptionNumbering = Dox2HtmlTransformer.CaptionNumbering.Numbered
  ) {
    def convert(ctx: Rule.Context, p: Dox): Option[Rule.ConversionResult] = tacticses.toStream.flatMap(_.convert(ctx, p)).headOption
  }
  object Rule {
    val empty = Rule()

    class Context(transformer: Dox2DomHtmlTransformer) {
      private def _factory = transformer._factory

      def element(tag: HtmlTag, attrs: XmlAttributes): Element =
        _factory.element(tag.name, attrs)

      def text(p: String): DomText = _factory.text(p)
    }

    sealed trait NodeKind extends NamedValueInstance {
      def isAccept(p: Dox): Boolean
    }
    object NodeKind extends EnumerationClass[NodeKind] {
      val elements = Vector()
    }
    case object DProgram extends NodeKind {
      val name = "program"

      def isAccept(p: Dox): Boolean = p.isInstanceOf[Program]
    }
    case object DConsole extends NodeKind {
      val name = "console"

      def isAccept(p: Dox): Boolean = p.isInstanceOf[Console]
    }

    sealed trait HtmlTag extends NamedValueInstance {
    }
    object HtmlTag extends EnumerationClass[NodeKind] {
      val elements = Vector()
    }
    case object HPre extends HtmlTag {
      val name = "pre"
    }

    sealed trait ConversionResult
    case class CompleteConversion(result: Node) extends ConversionResult
    case class ElementConversion(element: Element) extends ConversionResult
    case class AttributeOverwriteConversion(attributes: XmlAttributes) extends ConversionResult
    case class AttributeAppendConversion(attributes: XmlAttributes) extends ConversionResult

    trait Tactics {
      def convert(ctx: Context, p: Dox): Option[ConversionResult]
    }
    object Tactics {
      def apply(g: Guard, a: Action): Tactics = GuardActionTactics(g, a)

      def apply(pf: PartialFunction[Dox, Action]): Tactics = PartialFunctionTactics(pf)
    }

    case class GuardActionTactics(guard: Guard, action: Action) extends Tactics {
      def convert(ctx: Context, p: Dox): Option[ConversionResult] =
        if (guard.isAccept(p))
          action.convert(ctx, p)
        else
          None
    }

    case class PartialFunctionTactics(pf: PartialFunction[Dox, Action]) extends Tactics {
      def convert(ctx: Context, p: Dox): Option[ConversionResult] =
        if (pf.isDefinedAt(p))
          pf(p).convert(ctx, p)
        else
          None
    }

    trait Guard {
      def isAccept(p: Dox): Boolean
    }

    case class NodeKindGuard(kinds: Vector[NodeKind]) extends Guard {
      def isAccept(p: Dox) = kinds.exists(_.isAccept(p))
    }
    object NodeKindGuard {
      def apply(p: NodeKind, ps: NodeKind*): NodeKindGuard = NodeKindGuard(p +: ps.toVector)
    }

    trait Action {
      def convert(ctx: Context, p: Dox): Option[ConversionResult]
    }

    case class ElementAction(
      tag: HtmlTag,
      attributes: XmlAttributes
    ) extends Action {
      def convert(ctx: Context, p: Dox): Option[ConversionResult] = {
        val r = ctx.element(tag, attributes)
        Some(ElementConversion(r))
      }
    }
    object ElementAction {
      def apply(tag: HtmlTag, p: Tuple2[String, String], ps: Tuple2[String, String]*): ElementAction =
        ElementAction(tag, XmlAttributes.create(p +: ps.toVector))
    }

    case class TextAction(text: String) extends Action {
      def convert(ctx: Context, p: Dox): Option[ConversionResult] = {
        val r = ctx.text(text)
        Some(CompleteConversion(r))
      }
    }

    def apply(p: Tactics, ps: Tactics*): Rule = Rule(tacticses = p +: ps.toVector)
  }
}
