package org.smartdox.generators

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import org.goldenport.realm.Realm
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.smartdox.doxsite.DoxSite
import org.smartdox.generator.Context

/*
 * @since   Nov. 18, 2026
 * @version Nov. 18, 2026
 */
class NumberedHtmlRoutesSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "HTML consumer routes" should {
    "project the same numbered references through direct DoxSite and its generator" in {
      Given("a self-contained Dox source with a forward figure reference and an appendix")
      val parent = Files.createDirectories(Paths.get("target/numbered-html-routes"))
      val root = Files.createTempDirectory(parent, "site-")
      val directory = Files.createDirectories(root.resolve("guide"))
      val source = """# Guide

See xref:[#fig-example] and [[https://example.org][ordinary link]].

#+CAPTION: Example
#+LABEL: fig-example
[[example.png]]

#+APPENDIX:
#+LABEL: app-method
# Method

See xref:[#app-method].
"""
      Files.write(directory.resolve("example.dox"), source.getBytes(StandardCharsets.UTF_8))
      try {
        val context = Context.create()
        val config = DoxSite.Config.default.copy(strategy = DoxSite.Strategy.Full)
        implicit val i18ncontext = context.i18NContext
        When("the site is generated directly and through the common generator")
        val direct = DoxSite.create(context, root.toFile, None, config).toRealm(context)
        val input = Realm.create(DoxSite.realmConfig, root.toFile)
        val generated = new DoxSiteGenerator(context, config, None).generate(input)
        Then("both routes render localized captions, appendix headings and contents")
        List("en" -> ("Figure 1", "Appendix A"), "ja" -> ("図1", "付録A")).foreach { case (locale, (figure, appendix)) =>
          val directhtml = direct.getString(s"$locale/guide/example.html").get
          val generatedhtml = generated.getString(s"doxsite.d/$locale/guide/example.html").get
          List(directhtml, generatedhtml).foreach { html =>
            html should include (figure)
            html should include (appendix)
            html should include ("aria-label")
            html should include ("dox-ref-")
            html should include ("https://example.org")
            html should include ("example.png")
            val hrefs = "href=\"#(dox-ref-[^\"]+)\"".r.findAllMatchIn(html).map(_.group(1)).toVector
            hrefs.nonEmpty shouldBe true
            hrefs.foreach(id => html should include ("id=\"" + id + "\""))
          }
        }
      } finally {
        val stream = Files.walk(root)
        try {
          import scala.collection.JavaConverters._
          stream.iterator.asScala.toVector.reverse.foreach(Files.deleteIfExists)
        } finally stream.close()
      }
    }
  }
}
