package atc

/** Cross-platform unit tests for shared CLI option splitting and ASCII case folding. */
class CommandLineSuite extends munit.FunSuite:
  test("CommandLine.splitLongOption splits known --flag=value options and ignores unknown or malformed args"):
    assertEquals(CommandLine.splitLongOption("--model=echo/echo"), Some("--model" -> "echo/echo"))
    assertEquals(CommandLine.splitLongOption("--prompt=a=b=c"), Some("--prompt" -> "a=b=c"))
    assertEquals(CommandLine.splitLongOption("--client=menus"), Some("--client" -> "menus"))
    assertEquals(CommandLine.splitLongOption("--mode="), Some("--mode" -> ""))
    assertEquals(CommandLine.splitLongOption("--unknown=val"), None)
    assertEquals(CommandLine.splitLongOption("-m=echo"), None)
    assertEquals(CommandLine.splitLongOption("--model"), None)
    assertEquals(CommandLine.splitLongOption("--=val"), None)

  test("Letters.lowerCase lowercases without locale dependence (avoids Turkish dotless i)"):
    assertEquals(Letters.lowerCase("ABC-xyz_09!"), "abc-xyz_09!")
    assertEquals(Letters.lowerCase("INVISIBLE"), "invisible")
    assertEquals(Letters.lowerCase("ÜBER 中文"), "über 中文")
    assertEquals(Letters.lowerCase(""), "")
