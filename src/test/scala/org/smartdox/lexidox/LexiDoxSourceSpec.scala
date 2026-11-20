package org.smartdox.lexidox

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox.Document
import org.smartdox.parser.Dox2Parser

/* @since Nov. 20, 2026 */
class LexiDoxSourceSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "LexiDox source retention" should {
    "retain the exact opted-in input and leave legacy input unmarked" in {
      Given("a glossary source with Japanese text, markup and a LexiDox version")
      val source = "作品\n===\n\n# HEAD\n\nlexidox { version = 1 }\n\n# DEFINITION\n\n[作品](https://example.org/)\n"
      val legacy = "作品\n===\n\n# DEFINITION\n\n作品。\n"

      When("the ordinary SmartDox parser reads both documents")
      val opted = Dox2Parser.parse(source).asInstanceOf[Document]
      val ordinary = Dox2Parser.parse(legacy).asInstanceOf[Document]

      Then("the opted-in metadata keeps the exact source and legacy metadata has no attachment")
      opted.head.metadata.lexidoxSource.map(_.source) shouldBe Some(source)
      ordinary.head.metadata.lexidoxSource shouldBe None
    }
  }
}
