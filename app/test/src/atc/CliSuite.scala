package atc

import atc.perms.Mode

/** Regression tests for CLI option parsing (`Cli`). */
class CliSuite extends munit.FunSuite:
  test("values looking like --flag=value are not split when passed as a flag argument"):
    val promptFlag = Cli.parse(List("-p", "--output=json"))
    assertEquals(promptFlag.prompt, Some("--output=json"))
    assertEquals(promptFlag.output, Cli.OutputFormat.Text)

    val longPromptFlag = Cli.parse(List("--prompt=--output=json"))
    assertEquals(longPromptFlag.prompt, Some("--output=json"))
    assertEquals(longPromptFlag.output, Cli.OutputFormat.Text)

    val modelFlag = Cli.parse(List("-m", "--mode=local", "-p", "--model=other"))
    assertEquals(modelFlag.model, Some("--mode=local"))
    assertEquals(modelFlag.mode, None)
    assertEquals(modelFlag.prompt, Some("--model=other"))

  test("--flag=value works in flag position and rejects unknown or boolean flags"):
    val parsed = Cli.parse(List("--model=gpt", "--mode=readonly", "--output=json", "--prompt=a=b"))
    assertEquals(parsed.model, Some("gpt"))
    assertEquals(parsed.mode, Some(Mode.ReadOnly))
    assertEquals(parsed.output, Cli.OutputFormat.Json)
    assertEquals(parsed.prompt, Some("a=b"))

    intercept[IllegalArgumentException](Cli.parse(List("--help=true")))
    intercept[IllegalArgumentException](Cli.parse(List("--unknown=value")))
