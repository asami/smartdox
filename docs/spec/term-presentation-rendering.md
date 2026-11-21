# Resolved term presentation

A producer places `TermPresentation.marker(occurrence)` at each exact inline occurrence and supplies the same occurrence in `TermPresentation.Options`. IDs are unique within a document; term and concept identities and links are supplied by the producer. The renderer does not resolve labels or alter the knowledge graph. A missing profile label falls back to the authored label and language. Absent options preserve the normal renderer path.

`Dox2HtmlTransformer.Rule.termPresentation` selects the initial profile. When `editorEnabled` is true, a labelled native selector switches all marked occurrences repeatedly without replacing the link or adjacent content. Text and language are held in DOM attributes, never interpolated into executable script. Role styles use the typed font and RGB choices; emphasis is occurrence-specific. Links accept absolute HTTP(S) URIs with a host.

`Dox2LatexConverter` accepts `termPresentation` and fixes the selected profile at output. `PdfOperationClass.execute(env, command, dox, options)` typesets that AST through the LaTeX renderer and its normal workspace; `command.in` supplies the resource base directory and output naming. The original command entry points remain unchanged. Markers within code and program content do not undergo presentation.

For example, after the producer has selected the document locale and resolved its term identities:

```scala
import java.net.URI
import org.smartdox._
import org.smartdox.semanticweb.TermPresentation._
import org.smartdox.transformers.Dox2HtmlTransformer
import org.smartdox.converters.Dox2LatexConverter
import org.smartdox.service.operations.PdfOperationClass

val occurrence = Occurrence(
  "retry-1", "term:retry", "concept:retry", Some(new URI("https://example.org/terms/retry")),
  Label("再試行", "ja"), Some(Label("Retry", "en")),
  Some(Label("リトライ", "ja")), Some(Label("再試行", "ja")),
  Role.Ordinary, Emphasis.Normal
)
val document = Document(Head(), Body(List(Paragraph(List(Text("操作: "), marker(occurrence))))))
val options = Options(Profile.Japanese, editorEnabled = true, occurrences = Vector(occurrence))

// context, env and command are supplied by the embedding application.
val html = Dox2HtmlTransformer(context,
  Dox2HtmlTransformer.Rule(termPresentation = Some(options))).transform(document).take
val latex = new Dox2LatexConverter(termPresentation = Some(options)).convert(document).take
val pdf = PdfOperationClass.execute(env, command, document, options)
```

The caller owns locale selection and supplies the resolved labels in that locale. `command` must select the LaTeX renderer; `pdf.artifact` is the generated bag and `pdf.target` is the configured or default destination. The caller handles the artifact according to its normal output lifecycle.

The prelocalized AST entry points are `execute(env: Environment, cmd: PdfCommand, dox: Dox, options: TermPresentation.Options)` and `execute(env: Environment, cmd: PdfCommand, dox: Dox, options: TermPresentation.Options, locale: Option[String])`. The latter uses the locale for site-link projection and numbered labels without selecting the source locale again; the former passes `None`. Both use the ordinary PDF workspace and structured typesetting failures. HTML terms carry `smartdox-term` and either `smartdox-term-ordinary` or `smartdox-term-named-pattern`; switching retains these classes. LaTeX carries the selected validated language as the first argument of `\smartdoxterm{language}{text}`. Japanese serif and sans/mono choices additionally select Mincho and Gothic respectively.
