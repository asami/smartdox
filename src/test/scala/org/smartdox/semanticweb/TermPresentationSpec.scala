package org.smartdox.semanticweb

import java.net.URI
import org.scalatest.GivenWhenThen
import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import org.smartdox._

class TermPresentationSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  import TermPresentation._
  "Resolved term occurrences" should {
    "retain authored fallback and reject duplicate markers" in {
      Given("an occurrence with a missing Japanese profile")
      val occurrence = Occurrence("one", "term", "concept", Some(new URI("https://example.org/t")),
        Label("再試行", "ja"), Some(Label("Retry", "en")), None, None, Role.Ordinary, Emphasis.Normal)
      val options = Options(Profile.Japanese, false, Vector(occurrence))
      When("the Japanese label is selected")
      val label = occurrence.label(options.profile)
      Then("the authored text and language are retained")
      label shouldBe Label("再試行", "ja")
      intercept[IllegalArgumentException] {
        validate(Paragraph(List(marker(occurrence), marker(occurrence))), options)
      }
    }
    "accept complete language tags and retain their original spelling" in {
      Given("complete and incomplete language tags")
      When("labels are constructed")
      Then("complete tags retain their spelling and incomplete extensions are rejected")
      Label("value", "zh-Hant-TW").language shouldBe "zh-Hant-TW"
      Label("value", "ja-JP").language shouldBe "ja-JP"
      intercept[IllegalArgumentException] { Label("value", "en-a") }
    }
    "reject unsafe links and colors" in {
      Given("invalid typed presentation values")
      When("a color or link is constructed")
      Then("the values cannot reach a renderer")
      intercept[IllegalArgumentException] { Color(256, 0, 0) }
      intercept[IllegalArgumentException] {
        Occurrence("one", "term", "concept", Some(new URI("javascript:alert(1)")), Label("x", "en"),
          None, None, None, Role.Named, Emphasis.Bold)
      }
    }
  }
}
