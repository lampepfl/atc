package atc.sandbox

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Annotations.Annotation
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Contexts.{Context, ctx, inContext}
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameOps.{isReplWrapperName, stripModuleClassSuffix}
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.util.Spans.NoSpan

/** Declarative, compiler-symbol-based allowlist policy for the ATC sandbox.
  *
  * Every external symbol referenced by agent code is resolved by the Scala 3
  * typer and checked here against a default-deny allowlist before `posttyper`
  * and before any inline expansion or bytecode generation.
  *
  * In `safeMode = true`, Dotty's `language.experimental.safe` remains enabled
  * for `strictMutability` (tracking local `var`s, mutable fields, and `Array`s
  * in capture checking) and `SafeRefs` defense-in-depth, while this policy
  * closes `SafeRefs`' gaps (e.g. `scala.runtime`, `scala.util.Properties`,
  * `Object.getClass`, `new scala.StringBuilder`, untracked mutable types,
  * `InterruptedException`, `@nowarn`, and `try/catch` safety) and explicitly
  * `@assumeSafe`s curated pure JDK helpers (`System.{currentTimeMillis,
  * nanoTime, lineSeparator}`, `java.util.Base64`, `StandardCharsets`, read-only
  * `Charset`).
  *
  * In `safeMode = false`, the same default-deny allowlist runs with mutable
  * collections and `StringBuilder` added; import aliases remain freely usable
  * because checks operate on resolved compiler symbols rather than source text. */
object SandboxPolicy:

  /** Stable machine-readable rule IDs shared by policy tables and [[SandboxPlugin]]. */
  object RuleId:
    val AtcRuntime = "atc-runtime"
    val AtcHost = "atc-host"
    val IoConsole = "io-console"
    val IoPredefPrint = "io-predef-print"
    val IoSystemOut = "io-system-out"
    val IoSystemErr = "io-system-err"
    val IoSystemIn = "io-system-in"
    val CcUnsafeAnnot = "cc-unsafe-annot"
    val CcUnsafeCaps = "cc-unsafe-caps"
    val CcAssumeSafe = "cc-assume-safe"
    val JvmNative = "jvm-native"
    val JvmMonitor = "jvm-monitor"
    val JvmInvoke = "jvm-invoke"
    val JvmJdkInternal = "jvm-jdk-internal"
    val JvmSun = "jvm-sun"
    val JvmComSun = "jvm-com-sun"
    val LanguageImport = "language-import"
    val DirectiveUsing = "directive-using"
    val DirectiveImport = "directive-import"
    val SandboxDisallowed = "sandbox-disallowed"
    val MutableState = "mutable-state"
    val MutableBuilder = "mutable-builder"
    val MutableCollection = "mutable-collection"
    val ReflectGetClass = "reflect-getclass"
    val ReflectClass = "reflect-class"
    val ReflectSelectable = "reflect-selectable"
    val ReflectJava = "reflect-java"
    val ReflectScala = "reflect-scala"
    val CastEscape = "cast-escape"
    val SysLocale = "sys-locale"
    val SysTimezone = "sys-timezone"
    val SysProperties = "sys-properties"
    val SysExit = "sys-exit"
    val SysGetenv = "sys-getenv"
    val SysGetprop = "sys-getprop"
    val SysSetprop = "sys-setprop"
    val SysLoad = "sys-load"
    val SysSystem = "sys-system"
    val SysSystemImport = "sys-system-import"
    val SysThread = "sys-thread"
    val SysScala = "sys-scala"
    val FileIoJava = "file-io-java"
    val FileIoNio = "file-io-nio"
    val FileIoScala = "file-io-scala"
    val ProcBuilder = "proc-builder"
    val ProcRuntime = "proc-runtime"
    val ProcScala = "proc-scala"
    val NetJava = "net-java"
    val NetJavax = "net-javax"
    val ThrowableInterrupted = "throwable-interrupted"
    val ThrowableThreadDeath = "throwable-threaddeath"
    val Nowarn = "nowarn"
    val CatchHelper = "catch-helper"
    val CatchAll = "catch-all"
    val CatchHandler = "catch-handler"
    val CatchExtractor = "catch-extractor"
    val CatchFatal = "catch-fatal"
    val CatchTypeParam = "catch-type-param"
    val ClassLoader = "classloader"
    val ScalaRuntime = "scala-runtime"
    val ScalaQuoted = "scala-quoted"
    val DottyTools = "dotty-tools"
    val ScalaTools = "scala-tools"
    val Concurrency = "concurrency"
    val RejectSafe = "reject-safe"

  /** A policy rejection with a stable machine-readable rule id and actionable explanation. */
  final case class Denial(ruleId: String, message: String):
    def formatted: String = s"[$ruleId] $message"

  /** Normalized location of an external symbol: enclosing package, owner class
    * chain (dot-separated, module `$` suffixes and package objects stripped),
    * and the symbol's own simple name. */
  final case class SymPath(pkg: String, ownerClass: String, fullClassOrMember: String, member: String)

  /** Packages whose members are allowed by default in BOTH modes (subject to
    * per-class / per-member exclusions below). */
  private val AllowedPackagesBoth: Set[String] = Set(
    "atc.lib",
    "scala",
    "scala.collection",
    "scala.collection.immutable",
    "scala.collection.generic",
    "scala.math",
    "scala.util.matching",
    "scala.util.hashing",
    "scala.caps",
    "scala.compiletime",
    "scala.compiletime.ops",
    "scala.deriving",
    "java.math",
    "java.time",
    "java.time.chrono",
    "java.time.format",
    "java.time.temporal",
    "java.time.zone",
    "java.util.function",
  )

  /** Additional packages allowed only when `safeMode = false`. */
  private val AllowedPackagesMutable: Set[String] = Set(
    "scala.collection.mutable",
    "java.util.stream",
  )

  /** Packages where only a curated set of classes is allowed (wildcard imports
    * of these packages are allowed in source code since every referenced member
    * is still verified individually). */
  private val PartiallyAllowedPackagesBoth: Set[String] = Set(
    "java.lang",
    "java.util",
    "java.util.regex",
    "java.nio.charset",
    "scala.util",
    "scala.util.control",
    "scala.reflect",
    "scala.annotation",
    "scala.jdk",
    "scala.jdk.javaapi",
  )

  /** Classes allowed in partially-allowed packages in BOTH modes. Nested
    * classes/objects under an allowed class inherit admission unless excluded. */
  private val AllowedClassesBoth: Set[String] = Set(
    // Marker interface (needed for Scala LUBs like Product & Serializable; still banned in `catch`).
    "java.io.Serializable",
    // java.lang core & exceptions (excluding Error hierarchy, InterruptedException, ThreadDeath, Process*, Runtime, ClassLoader)
    "java.lang.Object",
    "java.lang.Boolean",
    "java.lang.Byte",
    "java.lang.Character",
    "java.lang.Short",
    "java.lang.Integer",
    "java.lang.Long",
    "java.lang.Float",
    "java.lang.Double",
    "java.lang.Void",
    "java.lang.Number",
    "java.lang.Enum",
    "java.lang.Record",
    "java.lang.Math",
    "java.lang.StrictMath",
    "java.lang.String",
    "java.lang.CharSequence",
    "java.lang.Comparable",
    "java.lang.Iterable",
    "java.lang.StackTraceElement",
    "java.lang.Class",
    "java.lang.System", // member-allowlisted to currentTimeMillis/nanoTime/lineSeparator
    "java.lang.Throwable",
    "java.lang.Exception",
    "java.lang.RuntimeException",
    "java.lang.ArithmeticException",
    "java.lang.ArrayIndexOutOfBoundsException",
    "java.lang.ArrayStoreException",
    "java.lang.ClassCastException",
    "java.lang.ClassNotFoundException",
    "java.lang.CloneNotSupportedException",
    "java.lang.EnumConstantNotPresentException",
    "java.lang.IllegalAccessException",
    "java.lang.IllegalArgumentException",
    "java.lang.IllegalMonitorStateException",
    "java.lang.IllegalStateException",
    "java.lang.IllegalThreadStateException",
    "java.lang.IndexOutOfBoundsException",
    "java.lang.InstantiationException",
    "java.lang.NegativeArraySizeException",
    "java.lang.NoSuchFieldException",
    "java.lang.NoSuchMethodException",
    "java.lang.NullPointerException",
    "java.lang.NumberFormatException",
    "java.lang.ReflectiveOperationException",
    "java.lang.SecurityException",
    "java.lang.StringIndexOutOfBoundsException",
    "java.lang.TypeNotPresentException",
    "java.lang.UnsupportedOperationException",
    // java.util pure helpers
    "java.util.Locale",
    "java.util.TimeZone",
    "java.util.UUID",
    "java.util.Objects",
    "java.util.Optional",
    "java.util.OptionalInt",
    "java.util.OptionalLong",
    "java.util.OptionalDouble",
    "java.util.NoSuchElementException",
    "java.util.Comparator",
    "java.util.Currency",
    "java.util.HexFormat",
    "java.util.Base64",
    "java.util.Iterator",
    // java.util.regex (Pattern only in safeMode; Matcher added in mutable mode)
    "java.util.regex.Pattern",
    "java.util.regex.PatternSyntaxException",
    "java.util.regex.MatchResult",
    // java.nio.charset pure charset constants and read-only queries
    "java.nio.charset.StandardCharsets",
    "java.nio.charset.Charset",
    // scala.util pure subset (excludes Properties, DynamicVariable, Using, Random, CommandLineParser)
    "scala.util.Try",
    "scala.util.Success",
    "scala.util.Failure",
    "scala.util.Either",
    "scala.util.Left",
    "scala.util.Right",
    "scala.util.ChainingOps",
    "scala.util.ChainingSyntax",
    "scala.util.chaining",
    "scala.util.FromDigits",
    "scala.util.NotGiven",
    "scala.util.LowPriorityNotGiven",
    "scala.util.TupledFunction",
    "scala.util.boundary",
    // scala.util.control pure subset (excludes Exception, Breaks, NonLocalReturns, ControlThrowable)
    "scala.util.control.NonFatal",
    "scala.util.control.NoStackTrace",
    "scala.util.control.TailCalls",
    // scala.reflect safe subset (excludes Selectable and scala.reflect.runtime)
    "scala.reflect.ClassTag",
    "scala.reflect.Enum",
    "scala.reflect.TypeTest",
    "scala.reflect.Typeable",
    // scala.annotation safe subset (excludes nowarn, unchecked.*, experimental, MacroAnnotation)
    "scala.annotation.Annotation",
    "scala.annotation.StaticAnnotation",
    "scala.annotation.ConstantAnnotation",
    "scala.annotation.RefiningAnnotation",
    "scala.annotation.TypeConstraint",
    "scala.annotation.tailrec",
    "scala.annotation.switch",
    "scala.annotation.unused",
    "scala.annotation.deprecated",
    "scala.annotation.targetName",
    "scala.annotation.constructorOnly",
    "scala.annotation.implicitNotFound",
    "scala.annotation.implicitAmbiguous",
    "scala.annotation.showAsInfix",
    "scala.annotation.varargs",
    "scala.annotation.transparentTrait",
    "scala.annotation.unroll",
    "scala.annotation.publicInBinary",
    "scala.annotation.capability",
    "scala.annotation.retains",
    "scala.annotation.retainsByName",
    "scala.annotation.retainsCap",
    // Compiler-synthesized capture/type annotations (e.g. `fs.rd`, `T*`, sealed/enum).
    // Excludes `@sharable` and `@unshared`.
    "scala.annotation.internal.readOnlyCapability",
    "scala.annotation.internal.reachCapability",
    "scala.annotation.internal.onlyCapability",
    "scala.annotation.internal.exceptCapability",
    "scala.annotation.internal.requiresCapability",
    "scala.annotation.internal.Repeated",
    "scala.annotation.internal.Child",
    "scala.annotation.internal.RuntimeChecked",
    "scala.annotation.internal.MappedAlternative",
    "scala.annotation.internal.CaptureChecked",
    "scala.annotation.internal.WithPureFuns",
    "scala.annotation.internal.ContextResultCount",
    "scala.annotation.internal.ErasedParam",
    "scala.annotation.internal.InlineParam",
    // Pure compiler-generated wrappers in `scala.runtime` (primitives, enums, lazyZip).
    // Package `scala.runtime` itself stays forbidden (`LazyVals`, `Invoker`, `NonLocalReturnControl`,
    // `*Ref`, `Lazy*`, `ScalaRunTime`, `Statics`, etc. are all rejected).
    "scala.runtime.EnumValue",
    "scala.runtime.BoxedUnit",
    "scala.runtime.TupleXXL",
    "scala.runtime.RichBoolean",
    "scala.runtime.RichByte",
    "scala.runtime.RichChar",
    "scala.runtime.RichDouble",
    "scala.runtime.RichFloat",
    "scala.runtime.RichInt",
    "scala.runtime.RichLong",
    "scala.runtime.RichShort",
    "scala.runtime.ScalaNumberProxy",
    "scala.runtime.ScalaWholeNumberProxy",
    "scala.runtime.IntegralProxy",
    "scala.runtime.FractionalProxy",
    "scala.runtime.OrderedProxy",
    "scala.runtime.RangedProxy",
    "scala.runtime.Tuple2Zipped",
    "scala.runtime.Tuple3Zipped",
    "scala.runtime.ZippedIterable2",
    "scala.runtime.ZippedIterable3",
    // scala.jdk pure converters
    "scala.jdk.DurationConverters",
    "scala.jdk.OptionConverters",
    "scala.jdk.FunctionConverters",
    "scala.jdk.FunctionWrappers",
    "scala.jdk.OptionShape",
    "scala.jdk.Priority0FunctionExtensions",
    "scala.jdk.Priority1FunctionExtensions",
    "scala.jdk.Priority2FunctionExtensions",
    "scala.jdk.Priority3FunctionExtensions",
    "scala.jdk.javaapi.DurationConverters",
    "scala.jdk.javaapi.OptionConverters",
    "scala.jdk.javaapi.FunctionConverters",
  )

  /** Additional classes allowed only when `safeMode = false`. */
  private val AllowedClassesMutable: Set[String] = Set(
    "java.lang.StringBuilder",
    "java.lang.StringBuffer",
    "java.lang.Appendable",
    "java.lang.Thread", // member-allowlisted to read-only currentThread/getName/threadId/getId
    "java.util.Random",
    "java.util.ArrayList",
    "java.util.LinkedList",
    "java.util.HashMap",
    "java.util.LinkedHashMap",
    "java.util.TreeMap",
    "java.util.HashSet",
    "java.util.LinkedHashSet",
    "java.util.TreeSet",
    "java.util.ArrayDeque",
    "java.util.PriorityQueue",
    "java.util.BitSet",
    "java.util.Stack",
    "java.util.Vector",
    "java.util.Collections",
    "java.util.Arrays",
    "java.util.Collection",
    "java.util.List",
    "java.util.Set",
    "java.util.SortedSet",
    "java.util.NavigableSet",
    "java.util.Map",
    "java.util.SortedMap",
    "java.util.NavigableMap",
    "java.util.Queue",
    "java.util.Deque",
    "java.util.ListIterator",
    "java.util.Spliterator",
    "java.util.Enumeration",
    "java.util.StringJoiner",
    "java.util.StringTokenizer",
    "java.util.Formatter",
    "java.util.Date",
    "java.util.Calendar",
    "java.util.GregorianCalendar",
    "java.util.EnumMap",
    "java.util.EnumSet",
    "java.util.IdentityHashMap",
    "java.util.WeakHashMap",
    "java.util.AbstractList",
    "java.util.AbstractMap",
    "java.util.AbstractSet",
    "java.util.AbstractCollection",
    "java.util.AbstractQueue",
    "java.util.AbstractSequentialList",
    "java.util.SequencedCollection",
    "java.util.SequencedSet",
    "java.util.SequencedMap",
    "java.util.regex.Matcher",
    "scala.util.Random",
    "scala.util.Sorting",
    "scala.jdk.CollectionConverters",
    "scala.jdk.StreamConverters",
    "scala.jdk.javaapi.CollectionConverters",
    "scala.jdk.javaapi.StreamConverters",
  )

  /** Classes inside otherwise-allowed packages that are ALWAYS forbidden. */
  private val DeniedClassesBoth: Map[String, Denial] = Map(
    "atc.lib.Runtime" -> Denial(
      RuleId.AtcRuntime,
      "atc.lib.Runtime is internal to the sandbox and cannot be accessed from agent code",
    ),
    "atc.lib.Derivations" -> Denial(
      RuleId.AtcRuntime,
      "atc.lib.Derivations is internal to the sandbox and cannot be accessed from agent code",
    ),
    "scala.Console" -> Denial(RuleId.IoConsole, "scala.Console is forbidden; use println"),
    "scala.unchecked" -> Denial(RuleId.CcUnsafeAnnot, "@unchecked is forbidden in the sandbox"),
    "scala.native" -> Denial(RuleId.JvmNative, "@native is forbidden in the sandbox"),
    "scala.unsafeExceptions" -> Denial(RuleId.CcUnsafeCaps, "scala.unsafeExceptions is forbidden"),
    "scala.language" -> Denial(RuleId.LanguageImport, "language imports are managed by the sandbox"),
    "scala.languageFeature" -> Denial(RuleId.LanguageImport, "language features are managed by the sandbox"),
    "scala.App" -> Denial(RuleId.SandboxDisallowed, "scala.App is not allowed in the sandbox"),
    "scala.DelayedInit" -> Denial(RuleId.SandboxDisallowed, "scala.DelayedInit is not allowed in the sandbox"),
    "scala.main" -> Denial(RuleId.SandboxDisallowed, "@main is not allowed in the sandbox"),
    "scala.caps.assumeSafe" -> Denial(RuleId.CcAssumeSafe, "@assumeSafe may only be used by the library"),
    "scala.caps.rejectSafe" -> Denial(RuleId.CcAssumeSafe, "@rejectSafe may only be used by the library"),
    "scala.caps.unsafe" -> Denial(RuleId.CcUnsafeCaps, "caps.unsafe explicitly escapes capture checking"),
    "scala.caps.internal" -> Denial(RuleId.CcUnsafeCaps, "caps.internal is internal to capture checking"),
  )

  /** Classes inside otherwise-allowed packages that are forbidden ONLY in `safeMode = true`
    * (untracked mutable state that could leak secrets out of `Classified.map`). */
  private val DeniedClassesSafeOnly: Map[String, Denial] = Map(
    "scala.collection.immutable.LazyList" -> Denial(
      RuleId.MutableState,
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.LazyListBase" -> Denial(
      RuleId.MutableState,
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.LazyListIterable" -> Denial(
      RuleId.MutableState,
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.LazyListIterableBase" -> Denial(
      RuleId.MutableState,
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.Stream" -> Denial(
      RuleId.MutableState,
      "Stream memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.JavaConverters" -> Denial(
      RuleId.MutableState,
      "JavaConverters exposes mutable Java collections that safe mode does not track",
    ),
    "scala.Symbol" -> Denial(
      RuleId.MutableState,
      "scala.Symbol uses global mutable interning that safe mode does not track; use String instead",
    ),
    "scala.UniquenessCache" -> Denial(
      RuleId.MutableState,
      "scala.UniquenessCache is mutable state that safe mode does not track",
    ),
    "java.util.Locale.Builder" -> Denial(
      RuleId.MutableState,
      "Locale.Builder is mutable state that safe mode does not track; use Locale.forLanguageTag instead",
    ),
  )

  /** Classes whose members are explicitly allowlisted (everything else on the
    * class is rejected, and wildcard imports of the object are forbidden). */
  private val MemberAllowlistBoth: Map[String, Set[String]] = Map(
    "java.lang.System" -> Set("currentTimeMillis", "nanoTime", "lineSeparator"),
    "java.lang.Class" -> Set(
      "getName",
      "getSimpleName",
      "isInstance",
      "isAssignableFrom",
      "isPrimitive",
      "isArray",
      "isInterface",
      "isEnum",
      "isRecord",
      "isSealed",
      "toString",
      "hashCode",
      "equals",
    ),
  )

  private val MemberAllowlistMutableOnly: Map[String, Set[String]] = Map(
    "java.lang.Thread" -> Set("currentThread", "getName", "threadId", "getId"),
  )

  /** Members forbidden on otherwise-allowed classes in BOTH modes. */
  private val DeniedMembersBoth: Map[String, Map[String, Denial]] = Map(
    "java.lang.Object" -> Map(
      "getClass" -> Denial(RuleId.ReflectGetClass, "getClass is forbidden"),
      "wait" -> Denial(RuleId.JvmMonitor, "Object.wait is forbidden"),
      "notify" -> Denial(RuleId.JvmMonitor, "Object.notify is forbidden"),
      "notifyAll" -> Denial(RuleId.JvmMonitor, "Object.notifyAll is forbidden"),
      "clone" -> Denial(RuleId.JvmMonitor, "Object.clone is forbidden"),
      "finalize" -> Denial(RuleId.JvmMonitor, "Object.finalize is forbidden"),
    ),
    "scala.Any" -> Map(
      "getClass" -> Denial(RuleId.ReflectGetClass, "getClass is forbidden"),
      "asInstanceOf" -> Denial(RuleId.CastEscape, ".asInstanceOf is forbidden"),
      "$asInstanceOf$" -> Denial(RuleId.CastEscape, ".asInstanceOf is forbidden"),
    ),
    "scala.AnyRef" -> Map(
      "getClass" -> Denial(RuleId.ReflectGetClass, "getClass is forbidden"),
      "wait" -> Denial(RuleId.JvmMonitor, "wait is forbidden"),
      "notify" -> Denial(RuleId.JvmMonitor, "notify is forbidden"),
      "notifyAll" -> Denial(RuleId.JvmMonitor, "notifyAll is forbidden"),
      "clone" -> Denial(RuleId.JvmMonitor, "clone is forbidden"),
      "finalize" -> Denial(RuleId.JvmMonitor, "finalize is forbidden"),
    ),
    "scala.Predef" -> Map(
      "print" -> Denial(RuleId.IoPredefPrint, "Predef.print is forbidden; use println"),
      "println" -> Denial(RuleId.IoPredefPrint, "Predef.println is forbidden; use println"),
      "printf" -> Denial(RuleId.IoPredefPrint, "Predef.printf is forbidden; use println"),
      "readLine" -> Denial(RuleId.IoConsole, "Predef.readLine is forbidden; use ask"),
      "readBoolean" -> Denial(RuleId.IoConsole, "Predef.readBoolean is forbidden; use ask"),
      "readByte" -> Denial(RuleId.IoConsole, "Predef.readByte is forbidden; use ask"),
      "readShort" -> Denial(RuleId.IoConsole, "Predef.readShort is forbidden; use ask"),
      "readChar" -> Denial(RuleId.IoConsole, "Predef.readChar is forbidden; use ask"),
      "readInt" -> Denial(RuleId.IoConsole, "Predef.readInt is forbidden; use ask"),
      "readLong" -> Denial(RuleId.IoConsole, "Predef.readLong is forbidden; use ask"),
      "readFloat" -> Denial(RuleId.IoConsole, "Predef.readFloat is forbidden; use ask"),
      "readDouble" -> Denial(RuleId.IoConsole, "Predef.readDouble is forbidden; use ask"),
      "readf" -> Denial(RuleId.IoConsole, "Predef.readf is forbidden; use ask"),
      "readf1" -> Denial(RuleId.IoConsole, "Predef.readf1 is forbidden; use ask"),
      "readf2" -> Denial(RuleId.IoConsole, "Predef.readf2 is forbidden; use ask"),
      "readf3" -> Denial(RuleId.IoConsole, "Predef.readf3 is forbidden; use ask"),
    ),
    "java.util.Locale" -> Map(
      "setDefault" -> Denial(RuleId.SysLocale, "Locale.setDefault mutates global JVM state and is forbidden"),
    ),
    "java.util.TimeZone" -> Map(
      "setDefault" -> Denial(RuleId.SysTimezone, "TimeZone.setDefault mutates global JVM state and is forbidden"),
      "setID" -> Denial(RuleId.SysTimezone, "TimeZone.setID mutates shared state and is forbidden"),
      "setRawOffset" -> Denial(RuleId.SysTimezone, "TimeZone.setRawOffset mutates shared state and is forbidden"),
    ),
    "java.util.Base64.Encoder" -> Map(
      "wrap" -> Denial(RuleId.FileIoJava, "Base64.Encoder.wrap requires java.io.OutputStream and is forbidden"),
    ),
    "java.util.Base64.Decoder" -> Map(
      "wrap" -> Denial(RuleId.FileIoJava, "Base64.Decoder.wrap requires java.io.InputStream and is forbidden"),
    ),
    "java.nio.charset.Charset" -> Map(
      "newEncoder" -> Denial(RuleId.FileIoNio, "Charset.newEncoder is forbidden; use String.getBytes(charset)"),
      "newDecoder" -> Denial(RuleId.FileIoNio, "Charset.newDecoder is forbidden; use new String(bytes, charset)"),
      "encode" ->
        Denial(RuleId.FileIoNio, "Charset.encode returns ByteBuffer and is forbidden; use String.getBytes(charset)"),
      "decode" ->
        Denial(RuleId.FileIoNio, "Charset.decode requires ByteBuffer and is forbidden; use new String(bytes, charset)"),
    ),
  )

  /** Members forbidden on otherwise-allowed classes ONLY in `safeMode = true`. */
  private val DeniedMembersSafeOnly: Map[String, Map[String, Denial]] = Map(
    "java.lang.Throwable" -> Map(
      "addSuppressed" -> Denial(
        RuleId.MutableState,
        "Throwable.addSuppressed mutates state that safe mode does not track",
      ),
      "initCause" -> Denial(
        RuleId.MutableState,
        "Throwable.initCause mutates state that safe mode does not track",
      ),
      "setStackTrace" -> Denial(
        RuleId.MutableState,
        "Throwable.setStackTrace mutates state that safe mode does not track",
      ),
      "fillInStackTrace" -> Denial(
        RuleId.MutableState,
        "Throwable.fillInStackTrace mutates state that safe mode does not track",
      ),
    ),
    "java.lang.Math" -> Map(
      "random" -> Denial(
        RuleId.MutableState,
        "Math.random uses global mutable RNG state that safe mode does not track",
      ),
    ),
    "java.lang.StrictMath" -> Map(
      "random" -> Denial(
        RuleId.MutableState,
        "StrictMath.random uses global mutable RNG state that safe mode does not track",
      ),
    ),
    "java.util.UUID" -> Map(
      "randomUUID" -> Denial(
        RuleId.MutableState,
        "UUID.randomUUID uses global RNG state that safe mode does not track",
      ),
    ),
    "java.nio.charset.Charset" -> Map(
      "availableCharsets" -> Denial(
        RuleId.MutableState,
        "Charset.availableCharsets returns a java.util.SortedMap; use StandardCharsets or Charset.forName",
      ),
    ),
  )

  /** Whether `sym` was defined in agent/REPL code (inside an `rs$line$*` wrapper
    * or `:type`/`:doc`'s `$wrapper`), rather than an external library/JDK class. */
  def isUserDefined(sym: Symbol)(using Context): Boolean =
    if !sym.exists then true
    else
      sym.ownersIterator.exists: o =>
        o.name.isReplWrapperName ||
          (o.owner == defn.EmptyPackageClass && o.name.toString == "$wrapper")

  /** Canonical package/class/member path for an external symbol. */
  def pathOf(sym: Symbol)(using Context): SymPath =
    val pkgCls =
      if sym.is(Flags.Package) then if sym.is(Flags.ModuleVal) then sym.moduleClass else sym
      else sym.enclosingPackageClass
    val pkg =
      if !pkgCls.exists || pkgCls.isRoot || pkgCls == defn.EmptyPackageClass then ""
      else pkgCls.fullName.stripModuleClassSuffix.toString
    if sym.is(Flags.Package) then SymPath(pkg, "", pkg, "")
    else
      val parts = List.newBuilder[String]
      var cur = sym
      while cur.exists && !cur.is(Flags.Package) do
        if !cur.isPackageObject then
          parts += cur.name.stripModuleClassSuffix.toString
        cur = cur.owner
      val chain = parts.result().reverse // class... :: member (or just class...)
      val full = if pkg.isEmpty then chain.mkString(".") else s"$pkg.${chain.mkString(".")}"
      val ownerCls =
        if chain.size <= 1 then ""
        else if pkg.isEmpty then chain.init.mkString(".")
        else s"$pkg.${chain.init.mkString(".")}"
      SymPath(pkg, ownerCls, full, chain.lastOption.getOrElse(""))

  private val Found: Option[Unit] = Some(())

  /** Walk `clsName` and each enclosing class prefix (`a.b.C.D` -> `a.b.C` -> ...)
    * until `probe` returns `Some`. */
  private def findClassOrEnclosing[A](clsName: String)(probe: String => Option[A]): Option[A] =
    if clsName.isEmpty then None
    else
      probe(clsName).orElse:
        var idx = clsName.lastIndexOf('.')
        var found: Option[A] = None
        while idx > 0 && found.isEmpty do
          val prefix = clsName.substring(0, idx).nn
          probe(prefix) match
            case some @ Some(_) => found = some
            case None => idx = prefix.lastIndexOf('.')
        found

  /** Check whether a class full name matches an allowlist set directly or as a
    * nested class/object of an allowed enclosing class. */
  private def matchesClassOrEnclosing(clsName: String, allowed: Set[String]): Boolean =
    findClassOrEnclosing(clsName)(name => if allowed.contains(name) then Found else None).isDefined

  /** Lookup an exact or enclosing class entry in a map (for denied classes). */
  private def lookupClassOrEnclosing[A](clsName: String, table: Map[String, A]): Option[A] =
    findClassOrEnclosing(clsName)(table.get)

  private def matchesPkg(pkg: String, prefix: String): Boolean =
    pkg == prefix || pkg.startsWith(prefix + ".")

  private def matchesClass(target: String, owner: String, cls: String): Boolean =
    target == cls || owner == cls

  private val SystemMemberDenials: Map[String, Denial] = Map(
    "out" -> Denial(RuleId.IoSystemOut, "System.out is forbidden; use println"),
    "err" -> Denial(RuleId.IoSystemErr, "System.err is forbidden; use println"),
    "in" -> Denial(RuleId.IoSystemIn, "System.in is forbidden"),
    "exit" -> Denial(RuleId.SysExit, "System.exit is forbidden"),
    "getenv" -> Denial(RuleId.SysGetenv, "System.getenv is forbidden"),
    "getProperty" -> Denial(RuleId.SysGetprop, "System.getProperty is forbidden"),
    "getProperties" -> Denial(RuleId.SysGetprop, "System.getProperty is forbidden"),
    "setProperty" -> Denial(RuleId.SysSetprop, "System.setProperty is forbidden"),
    "setProperties" -> Denial(RuleId.SysSetprop, "System.setProperty is forbidden"),
    "clearProperty" -> Denial(RuleId.SysSetprop, "System.setProperty is forbidden"),
  )

  private val ExactClassDenials: Map[String, Denial] = Map(
    "java.lang.InterruptedException" -> Denial(
      RuleId.ThrowableInterrupted,
      "InterruptedException may not be used in agent code (throwing or catching it can defeat the interrupt/timeout)",
    ),
    "java.lang.ThreadDeath" -> Denial(
      RuleId.ThrowableThreadDeath,
      "ThreadDeath is the sandbox stop signal and may not be used in agent code",
    ),
    "scala.annotation.nowarn" -> Denial(
      RuleId.Nowarn,
      "@nowarn is forbidden: it would silence warnings the sandbox treats as errors, such as a non-local return",
    ),
    "scala.util.Properties" -> Denial(
      RuleId.SysProperties,
      "scala.util.Properties is forbidden: it reads environment variables and system properties",
    ),
    "scala.util.PropertiesTrait" -> Denial(
      RuleId.SysProperties,
      "scala.util.Properties is forbidden: it reads environment variables and system properties",
    ),
    "java.lang.Runtime" -> Denial(RuleId.ProcRuntime, "java.lang.Runtime is forbidden; use exec"),
    "scala.reflect.Selectable" -> Denial(
      RuleId.ReflectSelectable,
      "scala.reflect.Selectable (structural reflection) is forbidden",
    ),
  )

  private val CatchHelperClasses: List[String] = List(
    "scala.util.control.Exception",
    "scala.util.control.Breaks",
    "scala.util.control.NonLocalReturns",
  )

  private val ProcessClasses: Set[String] = Set(
    "java.lang.ProcessBuilder",
    "java.lang.Process",
    "java.lang.ProcessHandle",
  )

  private val StringBuilderClasses: Set[String] = Set(
    "scala.collection.mutable.StringBuilder",
    "java.lang.StringBuilder",
    "java.lang.StringBuffer",
  )

  private val PackageExplanations: Vector[(String, String, String => String)] = Vector(
    ("java.io", RuleId.FileIoJava, t => s"Direct java.io access ($t) is forbidden; use the file API"),
    ("java.nio", RuleId.FileIoNio, t => s"Direct java.nio access ($t) is forbidden; use the file API"),
    ("scala.io", RuleId.FileIoScala, t => s"Direct scala.io access ($t) is forbidden; use the file API"),
    ("scala.sys.process", RuleId.ProcScala, t => s"scala.sys.process ($t) is forbidden; use exec"),
    ("scala.sys", RuleId.SysScala, t => s"scala.sys ($t) is forbidden"),
    ("java.net", RuleId.NetJava, t => s"Direct java.net access ($t) is forbidden; use the http API"),
    ("javax.net", RuleId.NetJavax, t => s"Direct javax.net access ($t) is forbidden; use the http API"),
    ("java.lang.reflect", RuleId.ReflectJava, t => s"java.lang.reflect ($t) is forbidden"),
    ("scala.reflect.runtime", RuleId.ReflectScala, t => s"scala.reflect.runtime ($t) is forbidden"),
    ("java.lang.invoke", RuleId.JvmInvoke, t => s"java.lang.invoke ($t) is forbidden"),
    (
      "scala.runtime",
      RuleId.ScalaRuntime,
      t => s"scala.runtime ($t) is the compiler's support code and may not be used in agent code",
    ),
    ("scala.caps.unsafe", RuleId.CcUnsafeCaps, t => s"caps.unsafe ($t) explicitly escapes capture checking"),
    ("scala.quoted", RuleId.ScalaQuoted, t => s"scala.quoted ($t) is forbidden"),
    ("dotty", RuleId.DottyTools, t => s"dotty ($t) is forbidden"),
    ("scala.tools", RuleId.ScalaTools, t => s"scala.tools ($t) is forbidden"),
    ("scala.concurrent", RuleId.Concurrency, t => s"Direct concurrency API ($t) is forbidden; use parallel"),
    ("java.util.concurrent", RuleId.Concurrency, t => s"Direct concurrency API ($t) is forbidden; use parallel"),
    ("jdk", RuleId.JvmJdkInternal, t => s"jdk internal access ($t) is forbidden"),
    ("sun", RuleId.JvmSun, t => s"sun.* access ($t) is forbidden"),
    ("com.sun", RuleId.JvmComSun, t => s"com.sun.* access ($t) is forbidden"),
    ("scala.language", RuleId.LanguageImport, _ => "language imports are managed by the sandbox"),
  )

  /** Actionable denial message for a symbol that is outside the allowlist. */
  def explainDenied(path: SymPath, safeMode: Boolean): Denial =
    val target = path.fullClassOrMember
    val pkg = path.pkg
    val owner = if path.ownerClass.nonEmpty then path.ownerClass else target
    val untracked = if safeMode then " that safe mode does not track" else ""

    ExactClassDenials.get(target).orElse(ExactClassDenials.get(owner)).getOrElse:
      if target.startsWith("scala.annotation.unchecked") || target == "scala.unchecked" then
        Denial(RuleId.CcUnsafeAnnot, "unchecked annotations are forbidden in the sandbox")
      else if CatchHelperClasses.exists(matchesPkg(target, _)) then
        Denial(
          RuleId.CatchHelper,
          "scala.util.control.Exception, Breaks and NonLocalReturns are forbidden: they catch fatal errors, the stop signal or control throwables inside the library; use try/catch with a typed arm",
        )
      else if owner == "java.lang.System" then
        if target == "java.lang.System" then
          Denial(
            RuleId.SysSystem,
            "java.lang.System is forbidden (only currentTimeMillis, nanoTime, and lineSeparator are allowed)",
          )
        else
          SystemMemberDenials.get(path.member).getOrElse:
            if path.member.startsWith("load") then Denial(RuleId.SysLoad, "System.load/loadLibrary is forbidden")
            else
              Denial(
                RuleId.SysSystem,
                s"java.lang.System.${path.member} is forbidden (only currentTimeMillis, nanoTime, and lineSeparator are allowed)",
              )
      else if ProcessClasses.contains(target) || ProcessClasses.contains(owner) then
        Denial(RuleId.ProcBuilder, s"$target is forbidden; use exec")
      else if matchesClass(target, owner, "java.lang.Thread") then
        Denial(RuleId.SysThread, s"Direct java.lang.Thread access ($target) is forbidden; use parallel")
      else if target.endsWith("ClassLoader") || owner.endsWith("ClassLoader") then
        Denial(RuleId.ClassLoader, s"ClassLoader access ($target) is forbidden")
      else if owner == "java.lang.Class" then
        Denial(RuleId.ReflectClass, s"Reflective Class access ($target) is forbidden")
      else if StringBuilderClasses.contains(target) || StringBuilderClasses.contains(owner) then
        Denial(
          RuleId.MutableBuilder,
          s"StringBuilder is mutable state$untracked; build the string with mkString or concatenation, or a local var over an immutable collection",
        )
      else if matchesClass(target, owner, "scala.collection.mutable.Builder") ||
        (target.endsWith("Builder") && pkg.startsWith("scala.collection"))
      then
        Denial(
          RuleId.MutableBuilder,
          s"$target is mutable state$untracked; build collections with immutable combinators or a local var over an immutable collection",
        )
      else if matchesPkg(pkg, "scala.collection.mutable") then
        Denial(
          RuleId.MutableCollection,
          if safeMode then
            s"$target is not available in safe mode; use immutable collections or a local var over an immutable collection"
          else s"$target is forbidden",
        )
      else if matchesPkg(pkg, "java.util.stream") then
        Denial(RuleId.MutableState, s"$target is mutable one-shot state$untracked; use Scala collections")
      else if matchesClass(target, owner, "java.util.regex.Matcher") then
        Denial(
          RuleId.MutableState,
          s"java.util.regex.Matcher is mutable state$untracked; use scala.util.matching.Regex methods (findFirstIn, findAllIn, replaceAllIn)",
        )
      else if matchesClass(target, owner, "scala.util.Random") || matchesClass(target, owner, "java.util.Random") ||
        matchesPkg(pkg, "java.util.random")
      then Denial(RuleId.MutableState, s"$target is mutable RNG state$untracked")
      else if matchesPkg(pkg, "atc") && !matchesPkg(pkg, "atc.lib") then
        Denial(RuleId.AtcHost, s"application internals ($target) are not accessible")
      else
        PackageExplanations
          .collectFirst { case (prefix, ruleId, msg) if matchesPkg(pkg, prefix) => Denial(ruleId, msg(target)) }
          .getOrElse:
            val modeNote = if safeMode then " in safe mode" else ""
            Denial(RuleId.SandboxDisallowed, s"$target is not allowed$modeNote")

  /** Check whether an external (non-package) symbol is allowed by the sandbox policy. */
  def checkSymbol(sym: Symbol, safeMode: Boolean)(using Context): Option[Denial] =
    val growable = if safeMode then getClassIfDefined("scala.collection.mutable.Growable") else NoSymbol
    val shrinkable = if safeMode then getClassIfDefined("scala.collection.mutable.Shrinkable") else NoSymbol
    checkSymbol(sym, safeMode, growable, shrinkable)

  /** Variant accepting pre-resolved `Growable`/`Shrinkable` symbols to avoid repeated lookups per unit. */
  private[sandbox] def checkSymbol(
    sym: Symbol,
    safeMode: Boolean,
    growable: Symbol,
    shrinkable: Symbol,
  )(using Context): Option[Denial] =
    if !sym.exists || isUserDefined(sym) || sym == defn.OpsPackageClass || sym.owner == defn.OpsPackageClass then None
    else if sym.is(Flags.Package) then checkPackageExplicit(sym, safeMode)
    else
      val path = pathOf(sym)
      val clsName =
        if sym.isClass || sym.is(Flags.Module) || sym.isType then path.fullClassOrMember
        else path.ownerClass

      // 1. Check explicit class denials (both modes, then safe-only).
      val deniedClass =
        lookupClassOrEnclosing(clsName, DeniedClassesBoth).orElse(
          if safeMode then lookupClassOrEnclosing(clsName, DeniedClassesSafeOnly) else None
        )
      if deniedClass.isDefined then deniedClass
      // 2. In safeMode, reject any class/type deriving from `scala.collection.mutable.Growable`
      //    or `Shrinkable` (catches `List.newBuilder`, `VectorBuilder`, `HashMapBuilder`, etc.
      //    even when declared inside `scala.collection.immutable`).
      else if safeMode && isUntrackedMutableCollection(sym, growable, shrinkable) then
        Some(explainDenied(path, safeMode))
      else
        // 3. Member-level allowlists (e.g. `java.lang.System`, `java.lang.Class`, `java.lang.Thread`).
        val isMember = !(sym.isClass || sym.is(Flags.Module) || sym.isType)
        val allowlistForOwner = MemberAllowlistBoth.get(clsName).orElse(
          if !safeMode then MemberAllowlistMutableOnly.get(clsName) else None
        )
        allowlistForOwner match
          case Some(allowedMembers) =>
            if isMember then
              if allowedMembers.contains(path.member) then None
              else Some(explainDenied(path, safeMode))
            else if clsName == "java.lang.System" then Some(explainDenied(path, safeMode))
            else None
          case None =>
            // 4. Explicit member denials on otherwise-allowed classes.
            val deniedMember =
              if !isMember then None
              else
                DeniedMembersBoth.get(clsName).flatMap(_.get(path.member)).orElse(
                  if safeMode then DeniedMembersSafeOnly.get(clsName).flatMap(_.get(path.member)) else None
                )
            if deniedMember.isDefined then deniedMember
            else
              // 5. Honor explicit `@rejectSafe` annotations (e.g. on `atc.lib` internals)
              //    before the default-deny package/class allowlist can admit the symbol.
              rejectSafeDenial(sym) match
                case some @ Some(_) => some
                case None =>
                  // 6. Check default-deny package & class allowlist.
                  val pkgAllowed =
                    AllowedPackagesBoth.contains(path.pkg) || (!safeMode && AllowedPackagesMutable.contains(path.pkg))
                  if pkgAllowed then None
                  else
                    val clsAllowed =
                      matchesClassOrEnclosing(clsName, AllowedClassesBoth) ||
                        (!safeMode && matchesClassOrEnclosing(clsName, AllowedClassesMutable))
                    if clsAllowed then None
                    else Some(explainDenied(path, safeMode))

  /** Check an explicitly imported or selected package symbol (e.g. `import java.io.*`
    * or `import java.{io as jio}` or `import scala.runtime.*`). */
  def checkPackageExplicit(pkgSym: Symbol, safeMode: Boolean)(using Context): Option[Denial] =
    val path = pathOf(pkgSym)
    val pkg = path.pkg
    if pkg.isEmpty || pkg == "_root_" then None
    else if AllowedPackagesBoth.contains(pkg) || PartiallyAllowedPackagesBoth.contains(pkg) then None
    else if !safeMode && AllowedPackagesMutable.contains(pkg) then None
    else Some(explainDenied(path, safeMode))

  /** Check a wildcard import/export target (`import expr.*` / `export expr.*`). */
  def checkWildcardTarget(sym: Symbol, safeMode: Boolean)(using Context): Option[Denial] =
    if !sym.exists || isUserDefined(sym) then None
    else if sym.is(Flags.Package) then checkPackageExplicit(sym, safeMode)
    else
      val path = pathOf(sym)
      val clsName = path.fullClassOrMember
      if MemberAllowlistBoth.contains(clsName) || (!safeMode && MemberAllowlistMutableOnly.contains(clsName)) then
        Some(
          Denial(
            if clsName == "java.lang.System" then RuleId.SysSystemImport else RuleId.SandboxDisallowed,
            s"Wildcard import/export of $clsName is forbidden; call only its permitted members explicitly",
          )
        )
      else checkSymbol(sym, safeMode)

  /** Whether `sym` is `@rejectSafe` (or owned by a `@rejectSafe` symbol). */
  private def rejectSafeDenial(sym: Symbol)(using Context): Option[Denial] =
    sym.ownersIterator
      .takeWhile(cur => cur.exists && !cur.is(Flags.Package))
      .flatMap(_.getAnnotation(defn.RejectSafeAnnot))
      .nextOption()
      .map: annot =>
        val path = pathOf(sym)
        val reason = annot.argumentConstantString(0).filter(_.nonEmpty).getOrElse("it is tagged @rejectSafe")
        Denial(RuleId.RejectSafe, s"Cannot refer to ${path.fullClassOrMember}: $reason")

  /** Whether `sym` is a class/object deriving from `scala.collection.mutable.Growable`
    * or `Shrinkable` (such as `VectorBuilder`, `HashMapBuilder`, `StringBuilder`). */
  private def isUntrackedMutableCollection(sym: Symbol, growable: Symbol, shrinkable: Symbol)(using Context): Boolean =
    val cls =
      if sym.isClass then sym
      else if sym.is(Flags.ModuleVal) then sym.moduleClass
      else NoSymbol
    cls.exists && ((growable.exists && cls.derivesFrom(growable)) || (shrinkable.exists && cls.derivesFrom(shrinkable)))

  private def deniedMemberNames(clsName: String): Set[String] =
    DeniedMembersBoth.getOrElse(clsName, Map.empty).keySet ++ DeniedMembersSafeOnly.getOrElse(clsName, Map.empty).keySet

  /** Mark ATC's curated pure JDK helpers with `@assumeSafe` so Dotty's `SafeRefs`
    * (running right after our phase in `PostTyper`) admits them alongside our
    * allowlist while keeping `SafeRefs` active as defense in depth. */
  def installExtraSafeRefs()(using Context): Unit =
    def addAssumeSafe(sym: Symbol): Unit =
      if sym.exists && !sym.infoOrCompleter.isInstanceOf[dotty.tools.dotc.core.SymDenotations.StubInfo] then
        val target = if sym.is(Flags.ModuleVal) then sym.moduleClass else sym
        if !target.hasAnnotation(defn.AssumeSafeAnnot) then
          inContext(ctx.withSource(target.source)):
            target.addAnnotation(Annotation(defn.AssumeSafeAnnot, NoSpan))

    def addRejectSafe(sym: Symbol): Unit =
      if sym.exists && !sym.infoOrCompleter.isInstanceOf[dotty.tools.dotc.core.SymDenotations.StubInfo] then
        if !sym.hasAnnotation(defn.RejectSafeAnnot) then
          inContext(ctx.withSource(sym.source)):
            sym.addAnnotation(Annotation(defn.RejectSafeAnnot, List(tpd.Literal(Constant(""))), NoSpan))
        if sym.is(Flags.ModuleVal) then addRejectSafe(sym.moduleClass)

    def assumeSafeClassAndModule(name: String, except: Set[String] = Set.empty): Unit =
      for sym <- List(getClassIfDefined(name), getModuleIfDefined(name)) if sym.exists do
        val target = if sym.is(Flags.ModuleVal) then sym.moduleClass else sym
        addAssumeSafe(target)
        for exc <- except do
          for n <- List(exc.toTermName, exc.toTypeName) do
            target.info.member(n).alternatives.foreach(m => addRejectSafe(m.symbol))

    // 1. java.lang.System: ONLY the allowlisted pure time/separator static methods (NOT System itself!).
    val sysMod = getModuleIfDefined("java.lang.System")
    if sysMod.exists then
      val sysCls = sysMod.moduleClass
      for m <- MemberAllowlistBoth.getOrElse("java.lang.System", Set.empty) do
        sysCls.info.member(m.toTermName).alternatives.foreach(alt => addAssumeSafe(alt.symbol))

    // 2. java.util.Base64 and its Encoder / Decoder (excluding denied members such as I/O stream `wrap`).
    assumeSafeClassAndModule("java.util.Base64")
    assumeSafeClassAndModule("java.util.Base64$Encoder", except = deniedMemberNames("java.util.Base64.Encoder"))
    assumeSafeClassAndModule("java.util.Base64$Decoder", except = deniedMemberNames("java.util.Base64.Decoder"))

    // 3. java.nio.charset.StandardCharsets and read-only Charset (excluding all denied Charset members).
    assumeSafeClassAndModule("java.nio.charset.StandardCharsets")
    assumeSafeClassAndModule("java.nio.charset.Charset", except = deniedMemberNames("java.nio.charset.Charset"))

    // 4. Pure Scala stdlib helpers missing `@assumeSafe` in 3.11 nightly.
    assumeSafeClassAndModule("scala.util.control.NonFatal")
