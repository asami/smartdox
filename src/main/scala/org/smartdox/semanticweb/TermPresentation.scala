package org.smartdox.semanticweb

import java.net.URI
import java.util.Locale
import org.goldenport.collection.VectorMap
import org.smartdox.{Dox, Html5Inline, Text}

/** Resolved, occurrence-scoped presentation supplied by the document producer. */
object TermPresentation {
  sealed trait Profile { def token: String }
  object Profile {
    case object Original extends Profile { val token = "original" }
    case object EstablishedJapanese extends Profile { val token = "established-japanese" }
    case object Japanese extends Profile { val token = "japanese" }
  }
  sealed trait Role
  object Role {
    case object Ordinary extends Role
    case object Named extends Role
  }
  sealed trait Emphasis
  object Emphasis {
    case object Normal extends Emphasis
    case object Bold extends Emphasis
    case object Italic extends Emphasis
    case object BoldItalic extends Emphasis
  }
  sealed trait Font
  object Font {
    case object Inherit extends Font
    case object Serif extends Font
    case object SansSerif extends Font
    case object Monospace extends Font
  }
  case class Color(red: Int, green: Int, blue: Int) {
    require(Vector(red, green, blue).forall(x => x >= 0 && x <= 255), "invalid RGB color")
    def css: String = f"#$red%02x$green%02x$blue%02x"
    def latex: String = s"$red,$green,$blue"
  }
  case class Style(font: Font = Font.Inherit, color: Option[Color] = None)
  case class Label(text: String, language: String) {
    require(text != null && _valid_language(language), "invalid label or language")
  }
  private def _valid_language(language: String): Boolean =
    if (language == null || language.isEmpty) false
    else try {
      new Locale.Builder().setLanguageTag(language).build()
      true
    } catch { case _: java.util.IllformedLocaleException => false }

  case class Occurrence(
    id: String, termId: String, conceptId: String, uri: Option[URI], authored: Label,
    original: Option[Label], establishedJapanese: Option[Label], japanese: Option[Label],
    role: Role, emphasis: Emphasis
  ) {
    require(id != null && id.matches("[A-Za-z][A-Za-z0-9_.:-]*"), "invalid occurrence ID")
    require(termId != null && termId.nonEmpty && conceptId != null && conceptId.nonEmpty, "missing identity")
    require(uri.forall(x => x.isAbsolute && Option(x.getHost).exists(_.nonEmpty) && Set("http", "https").contains(Option(x.getScheme).getOrElse("").toLowerCase(Locale.ROOT))), "unsafe URI")
    def label(profile: Profile): Label = (profile match {
      case Profile.Original => original
      case Profile.EstablishedJapanese => establishedJapanese
      case Profile.Japanese => japanese
    }).getOrElse(authored)
  }
  case class Options(
    profile: Profile, editorEnabled: Boolean, occurrences: Vector[Occurrence],
    ordinaryStyle: Style = Style(), namedStyle: Style = Style()
  ) {
    require(occurrences.map(_.id).distinct.size == occurrences.size, "duplicate occurrence ID")
    def occurrence(id: String): Option[Occurrence] = occurrences.find(_.id == id)
    def style(role: Role): Style = role match {
      case Role.Ordinary => ordinaryStyle
      case Role.Named => namedStyle
    }
  }
  def validate(dox: Dox, options: Options): Unit = {
    def _visit_(node: Dox): Vector[String] = {
      val own = node match {
        case marker: Html5Inline => marker.attribute(markerAttribute).toVector
        case _ => Vector.empty[String]
      }
      own ++ node.elements.toVector.flatMap(_visit_)
    }
    val ids = _visit_(dox)
    require(ids.distinct.size == ids.size, "duplicate term marker")
    require(ids.forall(id => options.occurrence(id).isDefined), "unknown term marker")
  }
  val markerAttribute = "data-smartdox-term-occurrence"
  def marker(occurrence: Occurrence): Html5Inline =
    Html5Inline("span", VectorMap(markerAttribute -> occurrence.id), List(Text(occurrence.authored.text)))
}
