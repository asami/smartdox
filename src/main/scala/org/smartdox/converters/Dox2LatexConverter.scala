package org.smartdox.converters

import scalaz._
import java.io.File
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import java.security.MessageDigest
import scala.util.control.NonFatal
import org.goldenport.context.Consequence
import org.goldenport.tree.TreeNode
import org.smartdox._
import org.smartdox.semanticweb.TermPresentation
import org.smartdox.converter.Dox2TextDocConverter
import org.smartdox.generator.{Context => GeneratorContext}
import org.smartdox.generators.KrokiCache
import org.smartdox.generators.KrokiGenerator
import org.smartdox.references.{NumberedReferenceIndex, NumberedTarget, NumberedTargetKind}
import org.smartdox.diagnostics.{RenderingDiagnosticStage, StructuredRenderingDiagnostic, StructuredRenderingDiagnosticException}

/*
 * @since   Jun.  2, 2026
 *  version Jun.  3, 2026
 *  version Sep.  7, 2026
 *  version Oct. 11, 2026
 * @version Nov. 30, 2026
 * @author  ASAMI, Tomoharu
 */
class Dox2LatexConverter(
  engine: Dox2LatexConverter.Engine = Dox2LatexConverter.Engine.LuaLatex,
  format: Dox2LatexConverter.Format = Dox2LatexConverter.Format.Standard,
  documentDate: Option[String] = None,
  affiliation: Option[String] = None,
  author: Option[String] = None,
  generatorContext: Option[GeneratorContext] = None,
  diagramDir: Option[File] = None,
  isDiagramGeneration: Boolean = false,
  diagramRenderer: Option[Dox2LatexConverter.DiagramRenderer] = None,
  resourceBaseDir: Option[File] = None,
  termPresentation: Option[TermPresentation.Options] = None
) extends Dox2TextDocConverter {
  import Dox2LatexConverter._

  def this(
    engine: Dox2LatexConverter.Engine,
    format: Dox2LatexConverter.Format,
    documentDate: Option[String],
    affiliation: Option[String],
    author: Option[String],
    generatorContext: Option[GeneratorContext],
    diagramDir: Option[File],
    isDiagramGeneration: Boolean,
    diagramRenderer: Option[Dox2LatexConverter.DiagramRenderer]
  ) = this(
    engine,
    format,
    documentDate,
    affiliation,
    author,
    generatorContext,
    diagramDir,
    isDiagramGeneration,
    diagramRenderer,
    None,
    None
  )

  def this(
    engine: Dox2LatexConverter.Engine,
    format: Dox2LatexConverter.Format,
    documentDate: Option[String],
    affiliation: Option[String],
    author: Option[String],
    generatorContext: Option[GeneratorContext],
    diagramDir: Option[File],
    isDiagramGeneration: Boolean,
    diagramRenderer: Option[Dox2LatexConverter.DiagramRenderer],
    resourceBaseDir: Option[File]
  ) = this(engine, format, documentDate, affiliation, author, generatorContext, diagramDir,
    isDiagramGeneration, diagramRenderer, resourceBaseDir, None)

  private var _term_in_code = false
  private var _numbered_index = NumberedReferenceIndex(Vector.empty, Vector.empty)
  private var _output_locale: Option[String] = None

  private[smartdox] def setOutputLocale(locale: Option[String]): Unit = _output_locale = locale

  private var _landscape_note: Option[Paragraph] = None
  private var _list_stack: List[String] = Nil
  private lazy val _kroki_generator: Option[KrokiGenerator] =
    generatorContext.map { ctx =>
      val dir = diagramDir.getOrElse(new File("kroki-cache.d"))
      new KrokiGenerator(ctx, KrokiCache(dir, false, ctx))
    }

  override def convert(dox: Dox): Consequence[String] = {
    termPresentation.foreach(options => TermPresentation.validate(dox, options))
    _numbered_index = dox match {
      case document: Document => NumberedReferenceIndex.build(document) match {
        case Right(index) => index
        case Left(diagnostics) => throw new StructuredRenderingDiagnosticException(diagnostics.head)
      }
      case _ => NumberedReferenceIndex(Vector.empty, Vector.empty)
    }
    Consequence {
      _preamble()
      Dox.toTree(dox).traverse(this, (node: TreeNode[Dox]) =>
        node.getContent.forall(x => !_excluded(x)))
      _postamble()
      sb_to_string()
    }
  }

  protected def section_Mark: String = ""
  protected def unorderd_List_Mark: String = ""
  protected def orderd_List_Mark: String = ""
  protected def definition_List_Term_Mark: String = ""
  protected def definition_List_Definition_Mark: String = ""
  protected def horizontal_Rule_Mark: String = "\\par\\hrule\\par"
  protected def bold_open: String = "\\textbf{"
  protected def bold_close: String = "}"
  protected def italic_open: String = "\\emph{"
  protected def italic_close: String = "}"
  protected def bolditalic_open: String = "\\textbf{\\emph{"
  protected def bolditalic_close: String = "}}"
  protected def code_open: String = "\\texttt{"
  protected def code_close: String = "}"
  override protected def is_ignore_img_in_figure: Boolean = true

  override protected def normalize_Text(p: String): String =
    _escape_latex(p)

  override protected def enter_head(node: TreeNode[Dox], p: Head): Unit = {
    p.titleDefault match {
      case Nil => // do nothing
      case xs =>
        val title = to_text(xs)
        format match {
          case Format.Standard => _standard_title(title)
          case Format.Business => _business_title(title, p)
        }
    }
    if (_numbered_index.targets.exists(_.kind == NumberedTargetKind.Appendix)) {
      sb_println("\\tableofcontents")
      sb_println()
    }
    done_traverse(node)
  }

  private def _excluded(p: Dox): Boolean =
    p.attribute("hidden").isDefined || p.attribute("aria-hidden").contains("true") ||
      p.attribute("role").exists(x => x == "presentation" || x == "none")

  override protected def enter_Section(p: Section): Unit = {
    val depth = section_bar("x").length
    val appendix = _target_for(p).exists(x => x.kind == NumberedTargetKind.Appendix || x.kind == NumberedTargetKind.AppendixSection)
    val command = if (appendix && depth > 5) _deep_section_name(depth) else _section_command(depth)
    sb_println(s"\\$command{${_inline(p.title)}}")
    _target_for(p).flatMap(_.label).foreach(x => sb_println(s"\\label{${_reference_label(x)}}"))
    if (appendix && p.contents.isEmpty)
      sb_println("\\leavevmode\\par\\penalty0")
    sb_println()
  }

  override protected def enter_NumberedReference(p: NumberedReference): Unit =
    sb_print(_numbered_reference(p))

  override protected def enter_AppendixMarker(p: AppendixMarker): Unit = {
    sb_println("\\appendix")
    sb_println("\\makeatletter")
    sb_println("\\def\\doxletter#1{\\ifcase#1\\or A\\or B\\or C\\or D\\or E\\or F\\or G\\or H\\or I\\or J\\or K\\or L\\or M\\or N\\or O\\or P\\or Q\\or R\\or S\\or T\\or U\\or V\\or W\\or X\\or Y\\or Z\\fi}")
    sb_println("\\def\\doxalph#1{\\ifnum#1>26 \\expandafter\\doxalph\\expandafter{\\number\\numexpr(#1-14)/26\\relax}\\expandafter\\doxletter\\expandafter{\\number\\numexpr#1-26*((#1-14)/26)\\relax}\\else\\doxletter{#1}\\fi}")
    sb_println("\\renewcommand{\\thesection}{\\doxalph{\\value{section}}}")
    sb_println("\\renewcommand{\\thesubsection}{\\thesection.\\arabic{subsection}}")
    sb_println("\\renewcommand{\\thesubsubsection}{\\thesubsection.\\arabic{subsubsection}}")
    sb_println("\\renewcommand{\\theparagraph}{\\thesubsubsection.\\arabic{paragraph}}")
    sb_println("\\renewcommand{\\thesubparagraph}{\\theparagraph.\\arabic{subparagraph}}")
    (6 to _appendix_depth).foreach { depth =>
      val name = _deep_section_name(depth)
      val parent = if (depth == 6) "subparagraph" else _deep_section_name(depth - 1)
      sb_println(s"\\expandafter\\def\\csname the$name\\endcsname{\\csname the$parent\\endcsname.\\arabic{$name}}")
    }
    sb_println(s"\\setcounter{secnumdepth}{${_appendix_depth.max(5)}}")
    val appendixname = if (!_output_locale.contains("en")) "付録" else "Appendix "
    sb_println(s"\\def\\doxappendixsection#1{$appendixname#1:}")
    sb_println("\\expandafter\\let\\csname doxformat@section\\endcsname\\doxappendixsection")
    sb_println("\\def\\@seccntformat#1{\\ifcsname doxformat@#1\\endcsname\\csname doxformat@#1\\endcsname{\\csname the#1\\endcsname}\\else\\csname the#1\\endcsname\\fi\\quad}")
    sb_println("\\addtocontents{toc}{\\protect\\doxappendixtoc}")
    sb_println("\\makeatother")
  }

  override protected def enter_Ul(p: Ul): Unit =
    _begin_list("itemize")

  override protected def leave_Ul(p: Ul): Unit =
    _end_list()

  override protected def enter_Ol(p: Ol): Unit =
    _begin_list("enumerate")

  override protected def leave_Ol(p: Ol): Unit =
    _end_list()

  override protected def enter_Dl(p: Dl): Unit =
    _begin_list("description")

  override protected def leave_Dl(p: Dl): Unit =
    _end_list()

  override protected def enter_Li(p: Li): Unit =
    sb_print("\\item ")

  override protected def enter_Dt(p: Dt): Unit =
    sb_print("\\item[")

  override protected def leave_Dt(p: Dt): Unit =
    sb_print("] ")

  override protected def enter_Dd(p: Dd): Unit = {}

  override def leave_Paragraph(p: Paragraph): Unit = {
    sb_println()
    sb_println()
    if (_landscape_note.exists(_ eq p)) {
      sb_println("\\end{landscape}")
      _landscape_note = None
    }
  }

  override protected def enter_Hyperlink(p: Hyperlink): Unit =
    if (_is_resolved_site_link(p))
      sb_print(s"\\href{${_escape_latex_url(p.href.toASCIIString)}}{")

  override protected def leave_Hyperlink(p: Hyperlink): Unit =
    if (_is_resolved_site_link(p))
      sb_print("}")

  override protected def enter_I18NFragment(p: I18NFragment): Unit = {}

  override protected def leave_I18NFragment(p: I18NFragment): Unit = {}

  override protected def enter_Figure(p: Figure): Unit = {
    val file = _image_include_file(p.img)
    sb_println("\\begin{figure}[htbp]")
    sb_println("\\centering")
    _print_image(file)
    val caption = _inline(p.caption.contents).trim
    if (p.caption.nonEmpty) {
      sb_println(s"\\caption{$caption}")
      p.label.foreach(x => sb_println(s"\\label{${_reference_label(x)}}"))
    }
    sb_println("\\end{figure}")
    sb_println()
  }

  override protected def enter_Img(p: Img): Unit = {
    val file = _image_include_file(p)
    sb_println("\\begin{center}")
    _print_image(file)
    sb_println("\\end{center}")
    sb_println()
  }

  private def _print_image(file: File): Unit =
    sb_println(s"\\includegraphics[width=\\linewidth,height=0.9\\textheight,keepaspectratio]{\\detokenize{${_diagram_path(file)}}}")

  private def _image_include_file(p: Img): File = {
    val source = _image_source_file(p)
    diagramDir.map(_copy_image(_, source)).getOrElse(source)
  }

  private def _image_source_file(p: Img): File = {
    val uri = p.src
    if (uri.isAbsolute) {
      if (!Option(uri.getScheme).exists(_.equalsIgnoreCase("file")))
        throw new IllegalArgumentException(s"Unsupported non-file image URI: $uri")
      _existing_image_source_file(p, new File(uri).toPath)
    } else {
      resourceBaseDir match {
        case Some(root) => _root_relative_image_source_file(p, root.toPath)
        case None =>
          _existing_image_source_file(p, new File(new File(".").getAbsoluteFile, uri.getPath).toPath)
      }
    }
  }

  private def _root_relative_image_source_file(p: Img, root: Path): File = {
    val rootpath = root.toFile.getCanonicalFile.toPath
    val sourcepath = try {
      Paths.get(Option(p.src.getPath).getOrElse(""))
    } catch {
      case _: java.nio.file.InvalidPathException =>
        throw new IllegalArgumentException(s"image.local.invalid-resource: ${_image_context(p, rootpath)}")
    }
    if (sourcepath.isAbsolute)
      throw new IllegalArgumentException(s"image.local.outside-resource-root: ${_image_context(p, sourcepath)} root=$rootpath")
    val candidate = rootpath.resolve(sourcepath).normalize
    if (!candidate.startsWith(rootpath))
      throw new IllegalArgumentException(s"image.local.outside-resource-root: ${_image_context(p, candidate)} root=$rootpath")
    if (!Files.isRegularFile(candidate))
      _missing_image_resource(p, candidate)
    val canonical = candidate.toRealPath()
    if (!canonical.startsWith(rootpath))
      throw new IllegalArgumentException(s"image.local.outside-resource-root: ${_image_context(p, canonical)} root=$rootpath")
    canonical.toFile
  }

  private def _existing_image_source_file(p: Img, source: Path): File = {
    if (!Files.isRegularFile(source))
      _missing_image_resource(p, source.toAbsolutePath.normalize)
    source.toFile
  }

  private def _missing_image_resource(p: Img, path: Path): Nothing =
    throw new IllegalArgumentException(s"image.local.missing-resource: ${_image_context(p, path)}")

  private def _image_context(p: Img, path: Path): String = {
    val location = p.location.map(_.toString).getOrElse("<absent>")
    s"location=$location source=${p.src} path=$path"
  }

  private def _copy_image(destinationdir: File, source: File): File = {
    if (!destinationdir.exists && !destinationdir.mkdirs())
      throw new IllegalArgumentException(s"Cannot create LaTeX image directory: ${destinationdir.getAbsolutePath}")
    if (!destinationdir.isDirectory)
      throw new IllegalArgumentException(s"LaTeX image directory is not a directory: ${destinationdir.getAbsolutePath}")
    val target = new File(destinationdir, _image_filename(source))
    val sourcepath = source.toPath.toAbsolutePath.normalize
    val targetpath = target.toPath.toAbsolutePath.normalize
    if (sourcepath != targetpath)
      Files.copy(sourcepath, targetpath, StandardCopyOption.REPLACE_EXISTING)
    target
  }

  private def _image_filename(source: File): String = {
    val name = source.getName
    val index = name.lastIndexOf('.')
    val (body, suffix) =
      if (index > 0) (name.substring(0, index), name.substring(index))
      else (name, "")
    val safebody = body.replaceAll("[^A-Za-z0-9._-]", "-")
    s"$safebody-${_sha256(Files.readAllBytes(source.toPath))}$suffix"
  }

  private def _reference_label(label: String): String =
    "doxref-" + label.getBytes(java.nio.charset.StandardCharsets.UTF_8).map(x => f"${x & 0xff}%02x").mkString

  private def _target_for(node: Dox): Option[NumberedTarget] =
    _numbered_index.targets.find(x => x.node.asInstanceOf[AnyRef] eq node.asInstanceOf[AnyRef])

  private def _numbered_reference(p: NumberedReference): String = {
    val target = _numbered_index.references.find(x => x.reference.asInstanceOf[AnyRef] eq p.asInstanceOf[AnyRef]).map(_.target).getOrElse {
      throw new StructuredRenderingDiagnosticException(StructuredRenderingDiagnostic(
        code = "document.reference.undefined", stage = RenderingDiagnosticStage.Parse,
        sourceIdentity = p.location.flatMap(_.uri).map(_.toString), line = p.location.flatMap(_.line),
        column = p.location.flatMap(_.offset), tokenContext = Some(p.target),
        cause = "reference-requires-document-context", terminal = true, retryable = false
      ))
    }
    val japanese = !_output_locale.contains("en")
    val prefix = target.kind match {
      case NumberedTargetKind.Figure => if (japanese) "図" else "Figure "
      case NumberedTargetKind.Table => if (japanese) "表" else "Table "
      case NumberedTargetKind.Appendix => if (japanese) "付録" else "Appendix "
      case _ => ""
    }
    prefix + "\\ref{" + _reference_label(target.label.get) + "}"
  }

  override protected def enter_Code(p: Code): Unit = {
    _term_in_code = true
    super.enter_Code(p)
  }

  override protected def leave_Code(p: Code): Unit = {
    super.leave_Code(p)
    _term_in_code = false
  }

  override protected def enter_Html5Inline(p: Html5Inline): Unit =
    if (!_term_in_code && termPresentation.isDefined && p.attribute(TermPresentation.markerAttribute).isDefined) {
      sb_print(_present_term(p))
      done_traverse(current_node)
    } else if (termPresentation.isEmpty || p.attribute(TermPresentation.markerAttribute).isEmpty)
      super.enter_Html5Inline(p)

  override protected def leave_Html5Inline(p: Html5Inline): Unit =
    if (termPresentation.isEmpty || p.attribute(TermPresentation.markerAttribute).isEmpty)
      super.leave_Html5Inline(p)

  private def _present_term(p: Html5Inline): String = {
    val options = termPresentation.get
    val id = p.attribute(TermPresentation.markerAttribute).get
    val occurrence = options.occurrence(id).getOrElse(throw new IllegalArgumentException("unknown term marker: " + id))
    val style = options.style(occurrence.role)
    val label = occurrence.label(options.profile)
    val japanese = new java.util.Locale.Builder().setLanguageTag(label.language).build().getLanguage == "ja"
    val font = style.font match {
      case TermPresentation.Font.Inherit => ""
      case TermPresentation.Font.Serif => if (japanese) "\\rmfamily\\mcfamily " else "\\rmfamily "
      case TermPresentation.Font.SansSerif => if (japanese) "\\sffamily\\gtfamily " else "\\sffamily "
      case TermPresentation.Font.Monospace => if (japanese) "\\ttfamily\\gtfamily " else "\\ttfamily "
    }
    val emphasis = occurrence.emphasis match {
      case TermPresentation.Emphasis.Normal => ""
      case TermPresentation.Emphasis.Bold => "\\bfseries "
      case TermPresentation.Emphasis.Italic => "\\itshape "
      case TermPresentation.Emphasis.BoldItalic => "\\bfseries\\itshape "
    }
    val color = style.color.map(x => "\\color[RGB]{" + x.latex + "}").getOrElse("")
    val text = "\\smartdoxterm{" + label.language + "}{" + font + emphasis + color + _escape_latex(label.text) + "}"
    occurrence.uri.map(x => "\\href{" + _escape_latex_url(x.toASCIIString) + "}{" + text + "}").getOrElse(text)
  }

  private def _inline(nodes: Seq[Dox]): String = nodes.filterNot(_excluded).map {
    case m: Code if termPresentation.isDefined => _escape_latex(m.toText)
    case m: Html5Inline if !_term_in_code && termPresentation.isDefined && m.attribute(TermPresentation.markerAttribute).isDefined => _present_term(m)
    case m: NumberedReference => _numbered_reference(m)
    case m: Text => _escape_latex(m.contents)
    case m => if (m.elements.nonEmpty) _inline(m.elements) else _escape_latex(m.toText)
  }.mkString

  private def _sha256(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(x => f"${x & 0xff}%02x").mkString

  override protected def enter_program(node: TreeNode[Dox], p: Program): Unit = {
    p.kind match {
      case Some(kind) if isDiagramGeneration && use_kroki(kind) =>
        _enter_diagram(kind, p)
      case _ =>
        _enter_verbatim_program(p)
    }
    done_traverse(node)
  }

  private def _enter_verbatim_program(p: Program): Unit = {
    sb_println("\\begin{verbatim}")
    sb_print(p.contents)
    if (!p.contents.endsWith("\n"))
      sb_println()
    sb_println("\\end{verbatim}")
    sb_println()
  }

  private def _enter_diagram(kind: String, p: Program): Unit =
    try {
      _diagram_file(kind, p.contents) match {
        case Some(file) =>
          val includeFile = _diagram_include_file(file)
          p.caption.foreach(x => sb_println(s"\\noindent\\textbf{${_escape_latex(x)}}\\\\"))
          sb_println("\\begin{center}")
          sb_println(s"\\includegraphics[width=\\linewidth,keepaspectratio]{\\detokenize{${_diagram_path(includeFile)}}}")
          sb_println("\\end{center}")
          sb_println()
        case None =>
          _enter_verbatim_program(p)
      }
    } catch {
      case NonFatal(e) =>
        on_DiagramGenerationFailure(kind, p.contents, e)
    }

  protected def on_DiagramGenerationFailure(kind: String, source: String, error: Throwable): Unit =
    _enter_diagram_error(kind, source, error)

  private def _enter_diagram_error(kind: String, source: String, error: Throwable): Unit = {
    _enter_diagnostic(DiagnosticBlock.error(
      s"Diagram render error ($kind)",
      _compact_error_message(error),
      "Diagram source",
      source
    ))
  }

  override protected def enter_DiagnosticBlock(p: DiagnosticBlock): Unit = {
    _enter_diagnostic(p)
  }

  private def _enter_diagnostic(p: DiagnosticBlock): Unit = {
    sb_println(s"\\noindent\\textbf{${_escape_latex(p.title)}}")
    sb_println()
    sb_println("\\begin{verbatim}")
    sb_println(p.message)
    for (label <- p.sourceLabel; source <- p.source) {
      sb_println()
      sb_println(s"$label:")
      sb_print(source)
      if (!source.endsWith("\n"))
        sb_println()
    }
    sb_println("\\end{verbatim}")
    sb_println()
  }

  private def _compact_error_message(error: Throwable): String =
    _compact_repeated_lines(Option(error.getMessage).getOrElse(error.toString))

  private def _compact_repeated_lines(message: String): String = {
    val lines = message.linesIterator.toVector
    val compacted = lines.foldLeft(Vector.empty[(String, Int)]) {
      case (Vector(), line) => Vector(line -> 1)
      case (acc, line) =>
        val (last, count) = acc.last
        if (last == line)
          acc.init :+ (last -> (count + 1))
        else
          acc :+ (line -> 1)
    }
    compacted.map {
      case (line, 1) => line
      case (line, n) => s"$line (repeated $n times)"
    }.mkString("\n")
  }

  private def _diagram_include_file(file: File): File =
    diagramDir.map { dir =>
      if (!dir.exists)
        dir.mkdirs()
      val target = new File(dir, file.getName)
      val sourcePath = file.toPath.toAbsolutePath.normalize
      val targetPath = target.toPath.toAbsolutePath.normalize
      if (sourcePath != targetPath)
        Files.copy(sourcePath, targetPath, StandardCopyOption.REPLACE_EXISTING)
      target
    }.getOrElse(file)

  private def _diagram_path(file: File): String =
    diagramDir.flatMap(_relative_path(_, file)).getOrElse(file.getAbsolutePath)

  private def _relative_path(base: File, file: File): Option[String] = {
    val basePath = base.toPath.toAbsolutePath.normalize
    val filePath = file.toPath.toAbsolutePath.normalize
    if (filePath.startsWith(basePath))
      Some(basePath.relativize(filePath).toString)
    else
      None
  }

  private def _diagram_file(kind: String, source: String): Option[File] =
    diagramRenderer.map(_.render(kind, source, "png")) orElse {
      _kroki_generator.map(_.generate(kind, source, "png").take)
    }

  protected def use_kroki(kind: String): Boolean =
    KrokiSource.contains(kind)

  override protected def enter_Table(p: Table): Unit = {
    val width = math.max(1, p.width)
    val business = format == Format.Business
    val landscape = p.attributes.get("latex-orientation").contains("landscape")
    val columns = _table_columns(width, business)
    if (landscape)
      sb_println("\\begin{landscape}")
    sb_println(s"\\begin{longtable}{$columns}")
    p.caption.foreach { c =>
      val label = p.label.map(x => s"\\label{${_reference_label(x)}}").getOrElse("")
      sb_println(s"\\caption{${_inline(c.elements)}}$label\\\\")
    }
    val headers = p.head.toList.filterNot(_excluded).flatMap(_.records).filterNot(_excluded)
    val rows = headers ++ (if (_excluded(p.body)) Nil else p.body.records.filterNot(_excluded)) ++
      p.foot.toList.filterNot(_excluded).flatMap(_.records).filterNot(_excluded)
    val heavy = "\\noalign{\\hrule height \\DoxHeavyRule}"
    if (business && rows.nonEmpty)
      sb_println(heavy)
    rows.zipWithIndex.foreach { case (row, index) =>
      val header = index < headers.size
      _row(row, header, if (business) width else 0)
      if (business && (index + 1 == headers.size || index + 1 == rows.size))
        sb_println(heavy)
      else if (business || header)
        sb_println("\\hline")
    }
    sb_println("\\end{longtable}")
    if (landscape) {
      _landscape_note = if (p.attributes.get("latex-keep-with-next").contains("paragraph"))
        current_node.getParent.flatMap { parent =>
          parent.children.lift(parent.indexOf(current_node) + 1).flatMap(_.getContent).collect {
            case paragraph: Paragraph => paragraph
          }
        }
      else None
      if (_landscape_note.isEmpty)
        sb_println("\\end{landscape}")
    }
    sb_println()
  }

  private def _table_columns(width: Int, business: Boolean): String = {
    val heavyCount = math.min(width + 1, 3)
    val rules = if (business)
      s"$heavyCount\\DoxHeavyRule-${width + 1 - heavyCount}\\arrayrulewidth"
    else
      s"${width + 1}\\arrayrulewidth"
    val column = s"p{\\dimexpr(\\linewidth-${2 * width}\\tabcolsep-$rules)/$width\\relax}"
    val heavy = "!{\\vrule width \\DoxHeavyRule}"
    def separator(index: Int): String =
      if (business && (index <= 1 || index == width)) heavy else "|"
    (0 until width).map(i => separator(i) + column).mkString + separator(width)
  }

  private def _preamble(): Unit = {
    engine match {
      case Engine.LuaLatex =>
        sb_println("\\documentclass[a4paper,11pt]{ltjsarticle}")
        sb_println("\\usepackage{luatexja}")
        _preamble_common(None)
      case Engine.UpLatex =>
        sb_println("\\documentclass[uplatex,a4j,11pt]{jsarticle}")
        sb_println("\\AtBeginDvi{\\special{papersize=210truemm,297truemm}}")
        _preamble_common(Some("dvipdfmx"))
    }
  }

  private def _preamble_common(driver: Option[String]): Unit = {
    val driverOption = driver.map(_ + ",").getOrElse("")
    sb_println(s"\\usepackage[${driverOption}a4paper,portrait,margin=25mm]{geometry}")
    val packagedriver = driver.map(d => s"[$d]").getOrElse("")
    sb_println(s"\\usepackage$packagedriver{pdflscape}")
    if (format == Format.Business) {
      sb_println("\\usepackage{array}")
      sb_println("\\newlength{\\DoxHeavyRule}")
      sb_println("\\setlength{\\DoxHeavyRule}{1.2pt}")
    }
    sb_println("\\usepackage{longtable}")
    sb_println("\\usepackage[justification=centering,singlelinecheck=false]{caption}")
    sb_println("\\setlength{\\intextsep}{16pt plus 3pt minus 2pt}")
    sb_println("\\setlength{\\textfloatsep}{20pt plus 3pt minus 2pt}")
    sb_println("\\setlength{\\LTpre}{16pt plus 3pt minus 2pt}")
    sb_println("\\setlength{\\LTpost}{16pt plus 3pt minus 2pt}")
    sb_println("\\usepackage{graphicx}")
    if (termPresentation.isDefined) {
      sb_println(s"\\usepackage$packagedriver{xcolor}")
      sb_println("\\newcommand{\\smartdoxterm}[2]{{#2}}")
    }
    sb_println(s"\\usepackage$packagedriver{hyperref}")
    if (_numbered_index.targets.exists(_.kind == NumberedTargetKind.Appendix)) {
      sb_println("\\makeatletter")
      (6 to _appendix_depth).foreach { depth =>
        val name = _deep_section_name(depth)
        val parent = if (depth == 6) "subparagraph" else _deep_section_name(depth - 1)
        sb_println(s"\\newcounter{$name}[$parent]")
        sb_println(s"\\expandafter\\def\\csname $name\\endcsname{\\@startsection{$name}{$depth}{0pt}{1ex}{0.5ex}{\\normalfont\\normalsize\\bfseries}}")
        sb_println(s"\\expandafter\\def\\csname l@$name\\endcsname{\\@dottedtocline{$depth}{${depth * 2}em}{4em}}")
        sb_println(s"\\expandafter\\def\\csname toclevel@$name\\endcsname{$depth}")
        sb_println(s"\\expandafter\\def\\csname theH$name\\endcsname{\\csname theH$parent\\endcsname.\\arabic{$name}}")
      }
      sb_println(s"\\setcounter{tocdepth}{${_appendix_depth.max(5)}}")
      val appendixname = if (!_output_locale.contains("en")) "付録" else "Appendix "
      sb_println(s"\\def\\doxappendixtoc{\\let\\doxoldsectiontoc\\l@section\\def\\l@section##1##2{\\begingroup\\let\\doxoldnumberline\\numberline\\def\\numberline####1{\\hbox{$appendixname####1:}\\quad}\\doxoldsectiontoc{##1}{##2}\\endgroup}}")
      sb_println("\\makeatother")
    }
    _output_locale.foreach { locale =>
      val japanese = locale == "ja"
      sb_println(s"\\renewcommand{\\figurename}{${if (japanese) "図" else "Figure"}}")
      sb_println(s"\\renewcommand{\\tablename}{${if (japanese) "表" else "Table"}}")
      if (_numbered_index.targets.exists(_.kind == NumberedTargetKind.Appendix))
        sb_println(s"\\renewcommand{\\contentsname}{${if (japanese) "目次" else "Contents"}}")
    }
    sb_println("\\begin{document}")
    sb_println()
  }

  private def _postamble(): Unit =
    sb_println("\\end{document}")

  private def _standard_title(title: String): Unit = {
    sb_println(s"\\title{${_escape_latex(title)}}")
    sb_println("\\date{}")
    sb_println("\\maketitle")
    sb_println()
  }

  private def _business_title(title: String, head: Head): Unit = {
    sb_println("\\begin{center}")
    sb_println(s"{\\Large\\bfseries ${_escape_latex(title)}}")
    sb_println("\\end{center}")
    sb_println("\\vspace{\\baselineskip}")
    val lines = Vector(
      documentDate.orElse(_metadata_date(head)).orElse(_non_empty(to_text(head.date))),
      _business_identity_line(head)
    ).flatten
    if (lines.nonEmpty) {
      sb_println("\\begin{flushright}")
      lines.init.foreach(x => sb_println(s"${_escape_latex(x)}\\\\"))
      sb_println(_escape_latex(lines.last))
      sb_println("\\end{flushright}")
      sb_println("\\vspace{\\baselineskip}")
    } else {
      sb_println("\\vspace{\\baselineskip}")
    }
    sb_println()
  }

  private def _business_identity_line(head: Head): Option[String] = {
    val xs = Vector(
      affiliation.orElse(_metadata_organization(head)),
      author.orElse(_metadata_author(head)).orElse(_non_empty(to_text(head.author)))
    ).flatten.map(_.trim).filter(_.nonEmpty)
    if (xs.isEmpty)
      None
    else
      Some(xs.mkString(" "))
  }

  private def _non_empty(p: String): Option[String] = {
    val s = p.trim
    if (s.isEmpty)
      None
    else
      Some(s)
  }

  private def _metadata_date(head: Head): Option[String] =
    head.metadata.getPublishedString(java.util.Locale.getDefault)

  private def _metadata_organization(head: Head): Option[String] =
    head.metadata.getOrganizationString(java.util.Locale.getDefault)

  private def _metadata_author(head: Head): Option[String] =
    head.metadata.getAuthorString(java.util.Locale.getDefault)

  private def _appendix_depth: Int =
    _numbered_index.targets.collect {
      case target if target.kind == NumberedTargetKind.Appendix || target.kind == NumberedTargetKind.AppendixSection =>
        target.number.count(_ == '.') + 1
    }.foldLeft(0)(_ max _)

  private def _deep_section_name(depth: Int): String = "dox" + ("x" * depth)

  private def _section_command(depth: Int): String =
    depth match {
      case n if n <= 1 => "section"
      case 2 => "subsection"
      case 3 => "subsubsection"
      case 4 => "paragraph"
      case _ => "subparagraph"
    }

  private def _begin_list(name: String): Unit = {
    _list_stack = name :: _list_stack
    sb_println(s"\\begin{$name}")
  }

  private def _end_list(): Unit = {
    val name = _list_stack.headOption.getOrElse("itemize")
    sb_println(s"\\end{$name}")
    sb_println()
    _list_stack = _list_stack.drop(1)
  }

  private def _row(p: TRecord, isHeader: Boolean, width: Int): Unit = {
    val values = p.fields.filterNot(_excluded).map(x => _inline(x.contents)).padTo(width, "")
    val rendered =
      if (isHeader)
        values.map(x => s"\\textbf{$x}")
      else
        values
    sb_println(rendered.mkString(" & ") + " \\\\")
  }

  private def _escape_latex(p: String): String =
    p.flatMap {
      case '\\' => "\\textbackslash{}"
      case '{' => "\\{"
      case '}' => "\\}"
      case '$' => "\\$"
      case '&' => "\\&"
      case '%' => "\\%"
      case '#' => "\\#"
      case '_' => "\\_"
      case '^' => "\\textasciicircum{}"
      case '~' => "\\textasciitilde{}"
      case c => c.toString
    }

  private def _escape_latex_url(p: String): String =
    p.flatMap {
      case '\\' => "\\textbackslash{}"
      case '{' => "\\{"
      case '}' => "\\}"
      case '%' => "\\%"
      case '#' => "\\#"
      case '&' => "\\&"
      case '_' => "\\_"
      case '^' => "\\textasciicircum{}"
      case '~' => "\\textasciitilde{}"
      case c => c.toString
    }

  private def _is_resolved_site_link(p: Hyperlink): Boolean =
    p.isSite &&
      Option(p.href.getScheme).exists(_.equalsIgnoreCase("https")) &&
      Option(p.href.getHost).exists(_.nonEmpty)
}

object Dox2LatexConverter {
  val KrokiSource = Vector("plantuml")

  trait DiagramRenderer {
    def render(kind: String, source: String, format: String): File
  }

  sealed trait Format {
    def name: String
  }

  object Format {
    case object Standard extends Format {
      val name = "standard"
    }

    case object Business extends Format {
      val name = "business"
    }

    def create(p: Option[String]): Format =
      p.map(_.trim.toLowerCase).filter(_.nonEmpty) match {
        case None | Some("standard") | Some("default") => Standard
        case Some("business") | Some("business-document") | Some("business-doc") => Business
        case Some(s) => sys.error(s"Unsupported LaTeX format: $s")
      }
  }

  sealed trait Engine {
    def name: String
  }

  object Engine {
    case object LuaLatex extends Engine {
      val name = "lualatex"
    }

    case object UpLatex extends Engine {
      val name = "uplatex"
    }

    def create(p: Option[String]): Engine =
      p.map(_.trim.toLowerCase).filter(_.nonEmpty) match {
        case None | Some("lua") | Some("lualatex") | Some("lua-latex") => LuaLatex
        case Some("up") | Some("uplatex") | Some("up-latex") => UpLatex
        case Some(s) => sys.error(s"Unsupported LaTeX engine: $s")
      }
  }
}
