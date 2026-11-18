package org.smartdox.references

import org.scalacheck.Gen
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */
class NumberedReferenceSyntaxSpec extends AnyWordSpec with Matchers with GivenWhenThen with ScalaCheckPropertyChecks {
  "numbered-reference labels" should {
    "preserve valid Unicode identity and require the leading reference marker" in {
      Given("valid case-sensitive labels")
      val labels = Gen.oneOf("fig-A", "図-知識", "é", "e\u0301", "🌱", "fig&x", "fig<x", "fig\"x")
      When("a label is admitted as a target and referenced")
      Then("the exact label is retained without normalization")
      forAll(labels) { label =>
        NumberedReferenceSyntax.isValidLabel(label) shouldBe true
        NumberedReferenceSyntax.referenceLabel("#" + label) shouldBe Some(label)
        NumberedReferenceSyntax.referenceLabel(label) shouldBe None
      }
    }

    "reject empty, whitespace, control, and reserved characters" in {
      Given("invalid label content")
      val invalid = Gen.oneOf("", "a b", "a\u00a0b", "a\nb", "a#b", "a[b", "a]b")
      When("the label occurs in a reference")
      Then("the reference cannot be admitted")
      forAll(invalid) { label =>
        NumberedReferenceSyntax.isValidLabel(label) shouldBe false
        NumberedReferenceSyntax.referenceLabel("#" + label) shouldBe None
      }
    }
  }

  "appendix ordinals" should {
    "use bijective letters across the alphabet boundary" in {
      Given("positive appendix ordinals")
      val examples = Vector(1 -> "A", 26 -> "Z", 27 -> "AA", 28 -> "AB", 52 -> "AZ", 53 -> "BA")
      When("the common numbering rule formats them")
      Then("the formatted values agree with the appendix contract")
      examples.foreach { case (ordinal, expected) =>
        NumberedReferenceSyntax.appendixNumber(ordinal) shouldBe Some(expected)
      }
      NumberedReferenceSyntax.appendixNumber(0) shouldBe None
    }
  }
}
