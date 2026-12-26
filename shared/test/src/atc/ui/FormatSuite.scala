package atc.ui

/** Cross-platform unit tests for [[Format]] (runs on both JVM and Scala Native). */
class FormatSuite extends munit.FunSuite:
  test("count formats short human-readable counts without trailing .0 and handles rounding boundaries"):
    assertEquals(Format.count(0), "0")
    assertEquals(Format.count(999), "999")
    assertEquals(Format.count(1234), "1.2k")
    assertEquals(Format.count(200_000), "200k")
    assertEquals(Format.count(999_950), "1M")
    assertEquals(Format.count(1_000_000), "1M")
    assertEquals(Format.count(1_234_567), "1.2M")

  test("grouped inserts locale-independent thousands separators"):
    assertEquals(Format.grouped(0), "0")
    assertEquals(Format.grouped(999), "999")
    assertEquals(Format.grouped(12_345), "12,345")
    assertEquals(Format.grouped(1_234_567), "1,234,567")

  test("contextUsage formats against a known window or as an estimate"):
    assertEquals(Format.contextUsage(45_200, Some(200_000)), "context 45.2k/200k (23%)")
    assertEquals(Format.contextUsage(199_000, Some(200_000)), "context 199k/200k (100%)")
    assertEquals(Format.contextUsage(45_200, None), "context ~45.2k")

  test("duration handles rounding boundaries and never prints 60 seconds"):
    assertEquals(Format.duration(9.96), "10 s")
    assertEquals(Format.duration(59.6), "1 min 0 s")
    assertEquals(Format.duration(60.0), "1 min 0 s")
    assertEquals(Format.duration(65.4), "1 min 5 s")
    assertEquals(Format.duration(119.6), "2 min 0 s")

  test("seconds formats whole-second countdowns and limits"):
    assertEquals(Format.seconds(0), "0 s")
    assertEquals(Format.seconds(59), "59 s")
    assertEquals(Format.seconds(60), "1 min 0 s")
    assertEquals(Format.seconds(125), "2 min 5 s")

  test("oneDecimal formats zero, positive, and negative numbers without stray minus signs"):
    assertEquals(Format.oneDecimal(0.0), "0.0")
    assertEquals(Format.oneDecimal(-0.04), "0.0")
    assertEquals(Format.oneDecimal(1.25), "1.3")
    assertEquals(Format.oneDecimal(-0.5), "-0.5")
    assertEquals(Format.oneDecimal(-1.5), "-1.5")

  test("plural handles default and irregular plural forms"):
    assertEquals(Format.plural(1, "item"), "1 item")
    assertEquals(Format.plural(2, "item"), "2 items")
    assertEquals(Format.plural(1, "process", "processes"), "1 process")
    assertEquals(Format.plural(2, "process", "processes"), "2 processes")
