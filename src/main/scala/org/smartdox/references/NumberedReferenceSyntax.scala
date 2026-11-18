package org.smartdox.references

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */

/** Rules shared by target admission and numbered-reference resolution. */
object NumberedReferenceSyntax {
  def isValidLabel(label: String): Boolean =
    label.nonEmpty && {
      val points = label.codePoints().toArray
      points.forall { point =>
        !Character.isWhitespace(point) && !Character.isSpaceChar(point) &&
          !Character.isISOControl(point) && point != '#' && point != '[' && point != ']'
      }
    }

  def referenceLabel(target: String): Option[String] =
    if (target.startsWith("#") && isValidLabel(target.substring(1)))
      Some(target.substring(1))
    else
      None

  /** Bijective base 26, used for top-level appendix ordinals. */
  def appendixNumber(ordinal: Int): Option[String] =
    if (ordinal <= 0) None
    else {
      @annotation.tailrec
      def _digits_(remaining: Int, result: String): String =
        if (remaining == 0) result
        else {
          val next = remaining - 1
          _digits_(next / 26, (('A' + next % 26).toChar.toString) + result)
        }
      Some(_digits_(ordinal, ""))
    }
}
