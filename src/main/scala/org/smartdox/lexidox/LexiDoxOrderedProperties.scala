package org.smartdox.lexidox

import scala.collection.JavaConverters._
import scala.util.Try
import com.typesafe.config.{ConfigFactory, ConfigValue, ConfigValueType}
import org.smartdox.metadata.DocumentPropertiesParser
import org.yaml.snakeyaml.Yaml
import org.yaml.snakeyaml.nodes.{Node, MappingNode, SequenceNode, ScalarNode, Tag}
import LexiDoxModel._

/* @since Nov. 20, 2026 */
/** Source-order projection of HEAD properties, before Config merges duplicate keys. */
object LexiDoxOrderedProperties {
  final case class Declaration(name: String, value: String, keyStart: Position, keyEnd: Position, valueStart: Position, valueEnd: Position)
  final case class DeclarationSource(firstLine: Int, declarations: Vector[Declaration])
  private case class Field(name: String, value: String, keyStart: Int, keyEnd: Int, valueStart: Int, valueEnd: Int)

  def parse(source: String): Option[Vector[Property]] = {
    if (DocumentPropertiesParser.isPropertiesText(source)) {
      // The HEAD shorthand treats every RHS as a string, including numbers.
      DocumentPropertiesParser.orderedShorthand(source).map(_.map { case (name, value) =>
        Property(name, Vector(StringValue(value)))
      })
    } else {
      val hocon = _fields(source).flatMap { fields =>
        val values = fields.map(field => _value(field.value).map(v => Property(field.name, Vector(v))))
        if (values.forall(_.nonEmpty)) Some(values.flatten) else None
      }
      hocon.orElse(_yaml(source))
    }
  }

  /** Positions are relative to the first character of the supplied HEAD text. */
  def declarations(source: String): Option[Vector[Declaration]] = {
    def _position_(offset: Int): Position = {
      val prefix = source.substring(0, offset)
      val line = prefix.count(_ == '\n') + 1
      val last = prefix.lastIndexOf('\n') + 1
      Position(line, prefix.codePointCount(last, prefix.length) + 1)
    }
    def _scan_(text: String, base: Int, prefix: String): Option[Vector[Declaration]] =
      _fields(text).flatMap { fields =>
        val result = fields.map { field =>
          val name = if (prefix.isEmpty) field.name else prefix + "." + field.name
          if (name == "lexidox" && field.value.startsWith("{") && field.value.endsWith("}"))
            _scan_(field.value.substring(1, field.value.length - 1), base + field.valueStart + 1, name)
          else if (name.startsWith("lexidox.")) Some(Vector(Declaration(name.stripPrefix("lexidox."), field.value,
            _position_(base + field.keyStart), _position_(base + field.keyEnd),
            _position_(base + field.valueStart), _position_(base + field.valueEnd))))
          else Some(Vector.empty[Declaration])
        }
        if (result.forall(_.nonEmpty)) Some(result.flatten.flatten) else None
      }
    _scan_(source, 0, "").orElse(_yaml_declarations(source))
  }

  /** Nested declarations of a raw presentation object, before HOCON merges keys. */
  final case class PresentationDeclaration(name: String, value: String, keyStart: Position, keyEnd: Position,
    valueStart: Position, valueEnd: Position, children: Vector[PresentationDeclaration])

  def presentationDeclarations(declaration: Declaration, firstLine: Int): Option[Vector[PresentationDeclaration]] = {
    val text = declaration.value
    def _position_(offset: Int): Position = {
      val prefix = text.substring(0, offset)
      val lines = prefix.count(_ == '\n')
      val last = prefix.lastIndexOf('\n') + 1
      val column = prefix.codePointCount(last, prefix.length) + 1
      Position(declaration.valueStart.line + firstLine - 1 + lines,
        if (lines == 0) declaration.valueStart.column + column - 1 else column)
    }
    def _array_ranges_(start: Int, end: Int): Option[Vector[(Int, Int)]] = {
      val ranges = Vector.newBuilder[(Int, Int)]
      var item = start
      var pos = start
      var depth = 0
      var quote = false
      var escape = false
      while (pos < end) {
        val c = text.charAt(pos)
        if (quote) {
          if (escape) escape = false else if (c == '\\') escape = true else if (c == '"') quote = false
        } else if (c == '"') quote = true
        else if (c == '#' || (c == '/' && pos + 1 < end && text.charAt(pos + 1) == '/')) {
          while (pos < end && text.charAt(pos) != '\n' && text.charAt(pos) != '\r') pos += 1
        } else if (c == '{' || c == '[') depth += 1
        else if (c == '}' || c == ']') depth -= 1
        else if (c == ',' && depth == 0) { ranges += ((item, pos)); item = pos + 1 }
        if (depth < 0) return None
        pos += 1
      }
      if (quote || depth != 0) None else { ranges += ((item, end)); Some(ranges.result()) }
    }
    def _bounds_(start: Int, end: Int): (Int, Int) = {
      var pos = start
      var first = end
      var last = start
      var quote = false
      var escape = false
      while (pos < end) {
        val c = text.charAt(pos)
        if (!quote && (c == '#' || (c == '/' && pos + 1 < end && text.charAt(pos + 1) == '/'))) {
          while (pos < end && text.charAt(pos) != '\n' && text.charAt(pos) != '\r') pos += 1
        } else {
          if (!c.isWhitespace || quote) { if (first == end) first = pos; last = pos + 1 }
          if (quote) {
            if (escape) escape = false else if (c == '\\') escape = true else if (c == '"') quote = false
          } else if (c == '"') quote = true
          pos += 1
        }
      }
      (first, last)
    }
    def _children_(start: Int, end: Int): Option[Vector[PresentationDeclaration]] = {
      val (begin, finish) = _bounds_(start, end)
      if (begin >= finish) Some(Vector.empty)
      else if (text.charAt(begin) == '{' && text.charAt(finish - 1) == '}') {
        _fields(text.substring(begin + 1, finish - 1)).flatMap { fields =>
          val items = fields.map { field =>
            val base = begin + 1
            _children_(base + field.valueStart, base + field.valueEnd).map { children =>
              PresentationDeclaration(field.name, field.value, _position_(base + field.keyStart),
                _position_(base + field.keyEnd), _position_(base + field.valueStart),
                _position_(base + field.valueEnd), children)
            }
          }
          if (items.forall(_.isDefined)) Some(items.flatten) else None
        }
      } else if (text.charAt(begin) == '[' && text.charAt(finish - 1) == ']') {
        _array_ranges_(begin + 1, finish - 1).flatMap { ranges =>
          val items = ranges.filter { case (a, b) => text.substring(a, b).trim.nonEmpty }.map { case (a, b) =>
            _children_(a, b).map { children =>
              val (first, last) = _bounds_(a, b)
              PresentationDeclaration("", text.substring(first, last), _position_(first), _position_(first),
                _position_(first), _position_(last), children)
            }
          }
          if (items.forall(_.isDefined)) Some(items.flatten) else None
        }
      } else Some(Vector.empty)
    }
    _children_(0, text.length)
  }

  private def _yaml_declarations(source: String): Option[Vector[Declaration]] =
    Try(new Yaml().compose(new java.io.StringReader(source))).toOption.flatMap {
      case root: MappingNode =>
        def _position_(mark: org.yaml.snakeyaml.error.Mark): Position =
          Position(mark.getLine + 1, mark.getColumn + 1)
        def _mapping_(node: MappingNode, prefix: String): Vector[Declaration] =
          node.getValue.asScala.toVector.flatMap { pair =>
            pair.getKeyNode match {
              case key: ScalarNode =>
                val name = if (prefix.isEmpty) key.getValue else prefix + "." + key.getValue
                pair.getValueNode match {
                  case child: MappingNode if name == "lexidox" => _mapping_(child, name)
                  case value if name.startsWith("lexidox.") => Vector(Declaration(name.stripPrefix("lexidox."),
                    value match { case scalar: ScalarNode => scalar.getValue; case _ => "" },
                    _position_(key.getStartMark), _position_(key.getEndMark),
                    _position_(value.getStartMark), _position_(value.getEndMark)))
                  case _ => Vector.empty
                }
              case _ => Vector.empty
            }
          }
        Some(_mapping_(root, ""))
      case _ => None
    }

  private def _yaml(source: String): Option[Vector[Property]] =
    Try(new Yaml().compose(new java.io.StringReader(source))).toOption.flatMap {
      case node: MappingNode => _yaml_mapping(node)
      case _ => None
    }

  private def _yaml_mapping(node: MappingNode): Option[Vector[Property]] = {
    val properties = node.getValue.asScala.toVector.map { tuple =>
      tuple.getKeyNode match {
        case key: ScalarNode => _yaml_value(tuple.getValueNode).map(x => Property(key.getValue, Vector(x)))
        case _ => None
      }
    }
    if (properties.forall(_.nonEmpty)) Some(properties.flatten) else None
  }

  private def _yaml_value(node: Node): Option[Value] = node match {
    case mapping: MappingNode => _yaml_mapping(mapping).map(ObjectValue)
    case sequence: SequenceNode =>
      val values = sequence.getValue.asScala.toVector.map(_yaml_value)
      if (values.forall(_.nonEmpty)) Some(ArrayValue(values.flatten)) else None
    case scalar: ScalarNode if scalar.getTag == Tag.STR => Some(StringValue(scalar.getValue))
    case scalar: ScalarNode if scalar.getTag == Tag.NULL => Some(NullValue)
    case scalar: ScalarNode if scalar.getTag == Tag.BOOL =>
      scalar.getValue.toLowerCase(java.util.Locale.ROOT) match {
        case "true" | "yes" | "on" => Some(BooleanValue(true))
        case "false" | "no" | "off" => Some(BooleanValue(false))
        case _ => None
      }
    case scalar: ScalarNode if scalar.getTag == Tag.INT || scalar.getTag == Tag.FLOAT =>
      Try(NumberValue(BigDecimal(scalar.getValue.replace("_", "")))).toOption
    case _ => None
  }

  private def _value(source: String): Option[Value] = {
    val s = source.trim
    if (s.startsWith("{") && s.endsWith("}"))
      _fields(s.substring(1, s.length - 1)).flatMap { fields =>
        val values = fields.map(field => _value(field.value).map(v => Property(field.name, Vector(v))))
        if (values.forall(_.nonEmpty)) Some(ObjectValue(values.flatten)) else None
      }
    else if (s.startsWith("[") && s.endsWith("]")) {
      _array_items(s.substring(1, s.length - 1)).flatMap { items =>
        val values = items.map(_value)
        if (values.forall(_.nonEmpty)) Some(ArrayValue(values.flatten)) else None
      }
    } else Try(ConfigFactory.parseString("v = " + s).root().get("v")).toOption.
      flatMap(value => Try(_config_value(value)).toOption.flatten)
  }

  private def _array_items(source: String): Option[Vector[String]] = {
    val items = Vector.newBuilder[String]
    var start = 0
    var pos = 0
    var depth = 0
    var quote = false
    var escape = false
    while (pos < source.length) {
      val c = source.charAt(pos)
      if (quote) {
        if (escape) escape = false else if (c == '\\') escape = true else if (c == '"') quote = false
      } else if (c == '"') quote = true
      else if (c == '{' || c == '[') depth += 1
      else if (c == '}' || c == ']') depth -= 1
      else if (c == ',' && depth == 0) {
        val item = source.substring(start, pos).trim
        if (item.isEmpty) return None
        items += item
        start = pos + 1
      }
      if (depth < 0) return None
      pos += 1
    }
    if (quote || depth != 0) None
    else {
      val tail = source.substring(start).trim
      if (tail.nonEmpty) items += tail
      Some(items.result())
    }
  }

  private def _config_value(value: ConfigValue): Option[Value] = value.valueType() match {
    case ConfigValueType.STRING => Some(StringValue(value.unwrapped().toString))
    case ConfigValueType.NUMBER => Try(NumberValue(BigDecimal(value.unwrapped().toString))).toOption
    case ConfigValueType.BOOLEAN => Some(BooleanValue(value.unwrapped().asInstanceOf[java.lang.Boolean].booleanValue()))
    case ConfigValueType.NULL => Some(NullValue)
    case ConfigValueType.LIST =>
      val values = value.asInstanceOf[com.typesafe.config.ConfigList].asScala.toVector.map(_config_value)
      if (values.forall(_.nonEmpty)) Some(ArrayValue(values.flatten)) else None
    // ConfigObject has already merged and reordered keys; never claim fidelity.
    case ConfigValueType.OBJECT => None
  }

  private def _fields(source: String): Option[Vector[Field]] = {
    val fields = Vector.newBuilder[Field]
    var pos = 0
    val size = source.length
    def _skip_(): Unit = {
      var again = true
      while (again && pos < size) {
        if (source.charAt(pos).isWhitespace || source.charAt(pos) == ',') pos += 1
        else if (source.charAt(pos) == '#' || (source.charAt(pos) == '/' && pos + 1 < size && source.charAt(pos + 1) == '/')) {
          while (pos < size && source.charAt(pos) != '\n' && source.charAt(pos) != '\r') pos += 1
        } else again = false
      }
    }
    while ({ _skip_(); pos < size }) {
      val start = pos
      if (source.charAt(pos) == '"') {
        pos += 1
        var escape = false
        while (pos < size && (source.charAt(pos) != '"' || escape)) {
          if (escape) escape = false else if (source.charAt(pos) == '\\') escape = true
          pos += 1
        }
        if (pos >= size) return None
        pos += 1
      } else while (pos < size && !source.charAt(pos).isWhitespace && !"=:{}[],".contains(source.charAt(pos))) pos += 1
      val keyend = pos
      val rawname = source.substring(start, pos)
      if (rawname.isEmpty) return None
      val name = if (rawname.startsWith("\"")) Try(ConfigFactory.parseString(rawname + "=0").root().keySet().asScala.head).toOption else Some(rawname)
      while (pos < size && (source.charAt(pos) == ' ' || source.charAt(pos) == '\t')) pos += 1
      if (pos >= size) return None
      if (source.charAt(pos) == '=' || source.charAt(pos) == ':') pos += 1
      else if (source.charAt(pos) != '{') return None
      while (pos < size && (source.charAt(pos) == ' ' || source.charAt(pos) == '\t')) pos += 1
      val begin = pos
      var depth = 0
      var quote = false
      var escape = false
      var done = false
      while (pos < size && !done) {
        val c = source.charAt(pos)
        if (quote) {
          if (escape) escape = false else if (c == '\\') escape = true else if (c == '"') quote = false
          pos += 1
        } else if (c == '"') { quote = true; pos += 1 }
        else if (c == '{' || c == '[') { depth += 1; pos += 1 }
        else if (c == '}' || c == ']') { depth -= 1; if (depth < 0) return None; pos += 1 }
        else if (depth == 0 && (c == ',' || c == '\n' || c == '\r' || c == '#')) done = true
        else pos += 1
      }
      if (quote || depth != 0 || begin == pos || name.isEmpty) return None
      val raw = source.substring(begin, pos)
      val end = begin + raw.reverse.dropWhile(_.isWhitespace).reverse.length
      fields += Field(name.get, raw.trim, start, keyend, begin, end)
    }
    Some(fields.result())
  }
}
