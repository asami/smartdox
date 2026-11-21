package org.smartdox.lexidox

import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import LexiDoxModel._

class LexiDoxOrderedPropertiesSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "The source metadata projection" should {
    "retain repeated names and nested values in source order" in {
      Given("HEAD properties containing repeated fields and an ordered object")
      val source = "title = \"one\"\ntitle = \"two\"\nextra { first = 1, second = true }\n"
      When("the declarations are projected before Config merges them")
      val properties = LexiDoxOrderedProperties.parse(source)
      Then("the declarations and their typed values retain their order")
      properties shouldBe Some(Vector(Property("title", Vector(StringValue("one"))),
        Property("title", Vector(StringValue("two"))),
        Property("extra", Vector(ObjectValue(Vector(Property("first", Vector(NumberValue(BigDecimal(1)))),
          Property("second", Vector(BooleanValue(true)))))))))
    }

    "retain YAML sequence and mapping order" in {
      Given("a YAML mapping with a sequence and repeated fields")
      val source = "extra:\n  labels:\n    - one\n    - two\n  enabled: true\nextra: again\n"
      When("the source is projected")
      val properties = LexiDoxOrderedProperties.parse(source)
      Then("both occurrences and nested sequence survive")
      properties shouldBe Some(Vector(Property("extra", Vector(ObjectValue(Vector(
        Property("labels", Vector(ArrayValue(Vector(StringValue("one"), StringValue("two"))))),
        Property("enabled", Vector(BooleanValue(true))))))), Property("extra", Vector(StringValue("again")))))
    }
  }
}
