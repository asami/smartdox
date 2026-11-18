package org.smartdox.service.operations

import java.nio.file.Files
import org.goldenport.cli.{Environment, Request}
import org.smartdox.diagnostics.StructuredRenderingDiagnosticException
import org.goldenport.io.IoUtils
import org.scalatest.GivenWhenThen
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class PdfLatexReferenceProcessSpec extends AnyWordSpec with Matchers with GivenWhenThen {
  "Local LaTeX reference checks" should {
    "reject unresolved target warnings while accepting literal question marks" in {
      Given("a local typesetter that emits a PDF and either an unresolved reference or ordinary prose")
      val root = Files.createTempDirectory("smartdox-reference-process")
      val tool = root.resolve("latexmk")
      val source = root.resolve("article.dox")
      val unresolved = root.resolve("unresolved.tex")
      val prose = root.resolve("prose.tex")
      val output = root.resolve("result.pdf")
      val script = """#!/bin/sh
        |set -eu
        |outdir=
        |tex=
        |for arg in "$@"; do
        |  case "$arg" in
        |    -outdir=*) outdir="${arg#-outdir=}" ;;
        |    *.tex) tex="$arg" ;;
        |  esac
        |done
        |name=${tex##*/}
        |name=${name%.tex}
        |printf '%%PDF-1.4\n' > "$outdir/$name.pdf"
        |case "$name" in
        |  unresolved) printf "%s\n" "LaTeX Warning: Reference \`target' on page 1 undefined" > "$outdir/$name.log" ;;
        |  *) printf '%s\n' 'A literal question mark?' > "$outdir/$name.log" ;;
        |esac
        |""".stripMargin
      Files.write(tool, script.getBytes("UTF-8"))
      tool.toFile.setExecutable(true) shouldBe true
      Files.write(source, Array.emptyByteArray)
      Files.write(unresolved, Array.emptyByteArray)
      Files.write(prose, Array.emptyByteArray)
      val request = Request.create(PdfOperationClass.specification, Array(
        "--renderer", "latex", "--dependency-mode", "local", "--latexmk", tool.toString, source.toString
      ))
      val command = PdfOperationClass.PdfCommand.create(request)
      try {
        When("each generated log is inspected after a successful typesetter process")
        intercept[PdfRendererExecution.PdfTypesettingNonzeroExit] {
          PdfRendererInvocation.runLatexPdf(command, unresolved, output)
        }
        PdfRendererInvocation.runLatexPdf(command, prose, output)

        Then("only the literal-question-mark document produces the requested PDF")
        Files.size(output) should be > 0L
      } finally {
        IoUtils.removeDirectory(root.toFile)
      }
    }
    "reject unresolved source references before launching a typesetter" in {
      Given("a Dox article with a missing target and a typesetter that records invocation")
      val root = Files.createTempDirectory("smartdox-source-reference")
      val source = root.resolve("article.dox")
      val tool = root.resolve("latexmk")
      val marker = root.resolve("started")
      Files.write(source, "* Main\n\nSee xref:[#missing].\n".getBytes("UTF-8"))
      Files.write(tool, ("#!/bin/sh\ntouch '" + marker.toString + "'\n").getBytes("UTF-8"))
      tool.toFile.setExecutable(true) shouldBe true
      val request = Request.create(PdfOperationClass.specification, Array(
        "--renderer", "latex", "--dependency-mode", "local", "--latexmk", tool.toString, source.toString
      ))
      val command = PdfOperationClass.PdfCommand.create(request)
      try {
        When("PDF generation is requested")
        val failure = intercept[StructuredRenderingDiagnosticException] {
          PdfOperationClass.execute(Environment.createJaJp(), command)
        }

        Then("the source diagnostic terminates the request before the typesetter starts")
        failure.diagnostic.code shouldBe "document.reference.undefined"
        Files.exists(marker) shouldBe false
      } finally {
        IoUtils.removeDirectory(root.toFile)
      }
    }
  }
}
