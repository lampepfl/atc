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
      "atc-runtime",
      "atc.lib.Runtime is internal to the sandbox and cannot be accessed from agent code",
    ),
    "atc.lib.Derivations" -> Denial(
      "atc-runtime",
      "atc.lib.Derivations is internal to the sandbox and cannot be accessed from agent code",
    ),
    "scala.Console" -> Denial("io-console", "scala.Console is forbidden; use println"),
    "scala.unchecked" -> Denial("cc-unsafe-annot", "@unchecked is forbidden in the sandbox"),
    "scala.native" -> Denial("jvm-native", "@native is forbidden in the sandbox"),
    "scala.unsafeExceptions" -> Denial("cc-unsafe-caps", "scala.unsafeExceptions is forbidden"),
    "scala.language" -> Denial("language-import", "language imports are managed by the sandbox"),
    "scala.languageFeature" -> Denial("language-import", "language features are managed by the sandbox"),
    "scala.App" -> Denial("sandbox-disallowed", "scala.App is not allowed in the sandbox"),
    "scala.DelayedInit" -> Denial("sandbox-disallowed", "scala.DelayedInit is not allowed in the sandbox"),
    "scala.main" -> Denial("sandbox-disallowed", "@main is not allowed in the sandbox"),
    "scala.caps.assumeSafe" -> Denial("cc-assume-safe", "@assumeSafe may only be used by the library"),
    "scala.caps.rejectSafe" -> Denial("cc-assume-safe", "@rejectSafe may only be used by the library"),
    "scala.caps.unsafe" -> Denial("cc-unsafe-caps", "caps.unsafe explicitly escapes capture checking"),
    "scala.caps.internal" -> Denial("cc-unsafe-caps", "caps.internal is internal to capture checking"),
  )

  /** Classes inside otherwise-allowed packages that are forbidden ONLY in `safeMode = true`
    * (untracked mutable state that could leak secrets out of `Classified.map`). */
  private val DeniedClassesSafeOnly: Map[String, Denial] = Map(
    "scala.collection.immutable.LazyList" -> Denial(
      "mutable-state",
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.LazyListBase" -> Denial(
      "mutable-state",
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.LazyListIterable" -> Denial(
      "mutable-state",
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.LazyListIterableBase" -> Denial(
      "mutable-state",
      "LazyList memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.immutable.Stream" -> Denial(
      "mutable-state",
      "Stream memoization is mutable state that safe mode does not track; use List, Vector, or View instead",
    ),
    "scala.collection.JavaConverters" -> Denial(
      "mutable-state",
      "JavaConverters exposes mutable Java collections that safe mode does not track",
    ),
    "scala.Symbol" -> Denial(
      "mutable-state",
      "scala.Symbol uses global mutable interning that safe mode does not track; use String instead",
    ),
    "scala.UniquenessCache" -> Denial(
      "mutable-state",
      "scala.UniquenessCache is mutable state that safe mode does not track",
    ),
    "java.util.Locale.Builder" -> Denial(
      "mutable-state",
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
      "getClass" -> Denial("reflect-getclass", "getClass is forbidden"),
      "wait" -> Denial("jvm-monitor", "Object.wait is forbidden"),
      "notify" -> Denial("jvm-monitor", "Object.notify is forbidden"),
      "notifyAll" -> Denial("jvm-monitor", "Object.notifyAll is forbidden"),
      "clone" -> Denial("jvm-monitor", "Object.clone is forbidden"),
      "finalize" -> Denial("jvm-monitor", "Object.finalize is forbidden"),
    ),
    "scala.Any" -> Map(
      "getClass" -> Denial("reflect-getclass", "getClass is forbidden"),
      "asInstanceOf" -> Denial("cast-escape", ".asInstanceOf is forbidden"),
      "$asInstanceOf$" -> Denial("cast-escape", ".asInstanceOf is forbidden"),
    ),
    "scala.AnyRef" -> Map(
      "getClass" -> Denial("reflect-getclass", "getClass is forbidden"),
      "wait" -> Denial("jvm-monitor", "wait is forbidden"),
      "notify" -> Denial("jvm-monitor", "notify is forbidden"),
      "notifyAll" -> Denial("jvm-monitor", "notifyAll is forbidden"),
      "clone" -> Denial("jvm-monitor", "clone is forbidden"),
      "finalize" -> Denial("jvm-monitor", "finalize is forbidden"),
    ),
    "scala.Predef" -> Map(
      "print" -> Denial("io-predef-print", "Predef.print is forbidden; use println"),
      "println" -> Denial("io-predef-print", "Predef.println is forbidden; use println"),
      "printf" -> Denial("io-predef-print", "Predef.printf is forbidden; use println"),
      "readLine" -> Denial("io-console", "Predef.readLine is forbidden; use ask"),
      "readBoolean" -> Denial("io-console", "Predef.readBoolean is forbidden; use ask"),
      "readByte" -> Denial("io-console", "Predef.readByte is forbidden; use ask"),
      "readShort" -> Denial("io-console", "Predef.readShort is forbidden; use ask"),
      "readChar" -> Denial("io-console", "Predef.readChar is forbidden; use ask"),
      "readInt" -> Denial("io-console", "Predef.readInt is forbidden; use ask"),
      "readLong" -> Denial("io-console", "Predef.readLong is forbidden; use ask"),
      "readFloat" -> Denial("io-console", "Predef.readFloat is forbidden; use ask"),
      "readDouble" -> Denial("io-console", "Predef.readDouble is forbidden; use ask"),
      "readf" -> Denial("io-console", "Predef.readf is forbidden; use ask"),
      "readf1" -> Denial("io-console", "Predef.readf1 is forbidden; use ask"),
      "readf2" -> Denial("io-console", "Predef.readf2 is forbidden; use ask"),
      "readf3" -> Denial("io-console", "Predef.readf3 is forbidden; use ask"),
    ),
    "java.util.Locale" -> Map(
      "setDefault" -> Denial("sys-locale", "Locale.setDefault mutates global JVM state and is forbidden"),
    ),
    "java.util.TimeZone" -> Map(
      "setDefault" -> Denial("sys-timezone", "TimeZone.setDefault mutates global JVM state and is forbidden"),
      "setID" -> Denial("sys-timezone", "TimeZone.setID mutates shared state and is forbidden"),
      "setRawOffset" -> Denial("sys-timezone", "TimeZone.setRawOffset mutates shared state and is forbidden"),
    ),
    "java.util.Base64.Encoder" -> Map(
      "wrap" -> Denial("file-io-java", "Base64.Encoder.wrap requires java.io.OutputStream and is forbidden"),
    ),
    "java.util.Base64.Decoder" -> Map(
      "wrap" -> Denial("file-io-java", "Base64.Decoder.wrap requires java.io.InputStream and is forbidden"),
    ),
    "java.nio.charset.Charset" -> Map(
      "newEncoder" -> Denial("file-io-nio", "Charset.newEncoder is forbidden; use String.getBytes(charset)"),
      "newDecoder" -> Denial("file-io-nio", "Charset.newDecoder is forbidden; use new String(bytes, charset)"),
      "encode" ->
        Denial("file-io-nio", "Charset.encode returns ByteBuffer and is forbidden; use String.getBytes(charset)"),
      "decode" ->
        Denial("file-io-nio", "Charset.decode requires ByteBuffer and is forbidden; use new String(bytes, charset)"),
    ),
  )

  /** Members forbidden on otherwise-allowed classes ONLY in `safeMode = true`. */
  private val DeniedMembersSafeOnly: Map[String, Map[String, Denial]] = Map(
    "java.lang.Throwable" -> Map(
      "addSuppressed" -> Denial(
        "mutable-state",
        "Throwable.addSuppressed mutates state that safe mode does not track",
      ),
      "initCause" -> Denial(
        "mutable-state",
        "Throwable.initCause mutates state that safe mode does not track",
      ),
      "setStackTrace" -> Denial(
        "mutable-state",
        "Throwable.setStackTrace mutates state that safe mode does not track",
      ),
      "fillInStackTrace" -> Denial(
        "mutable-state",
        "Throwable.fillInStackTrace mutates state that safe mode does not track",
      ),
    ),
    "java.lang.Math" -> Map(
      "random" -> Denial("mutable-state", "Math.random uses global mutable RNG state that safe mode does not track"),
    ),
    "java.lang.StrictMath" -> Map(
      "random" -> Denial(
        "mutable-state",
        "StrictMath.random uses global mutable RNG state that safe mode does not track",
      ),
    ),
    "java.util.UUID" -> Map(
      "randomUUID" -> Denial(
        "mutable-state",
        "UUID.randomUUID uses global RNG state that safe mode does not track",
      ),
    ),
    "java.nio.charset.Charset" -> Map(
      "availableCharsets" -> Denial(
        "mutable-state",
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
      val isTypeOrModule = sym.isClass || sym.is(Flags.Module) || sym.isType
      val full = if pkg.isEmpty then chain.mkString(".") else s"$pkg.${chain.mkString(".")}"
      if isTypeOrModule then
        val ownerCls =
          if chain.size <= 1 then ""
          else if pkg.isEmpty then chain.init.mkString(".")
          else s"$pkg.${chain.init.mkString(".")}"
        SymPath(pkg, ownerCls, full, chain.lastOption.getOrElse(""))
      else
        val ownerCls =
          if chain.size <= 1 then ""
          else if pkg.isEmpty then chain.init.mkString(".")
          else s"$pkg.${chain.init.mkString(".")}"
        SymPath(pkg, ownerCls, full, chain.lastOption.getOrElse(""))

  /** Check whether a class full name matches an allowlist set directly or as a
    * nested class/object of an allowed enclosing class. */
  private def matchesClassOrEnclosing(clsName: String, allowed: Set[String]): Boolean =
    if clsName.isEmpty then false
    else if allowed.contains(clsName) then true
    else
      var idx = clsName.lastIndexOf('.')
      var found = false
      while idx > 0 && !found do
        val prefix = clsName.substring(0, idx).nn
        if allowed.contains(prefix) then found = true
        else idx = prefix.lastIndexOf('.')
      found

  /** Lookup an exact or enclosing class entry in a map (for denied classes). */
  private def lookupClassOrEnclosing[A](clsName: String, table: Map[String, A]): Option[A] =
    if clsName.isEmpty then None
    else
      table.get(clsName).orElse:
        var idx = clsName.lastIndexOf('.')
        var found: Option[A] = None
        while idx > 0 && found.isEmpty do
          val prefix = clsName.substring(0, idx).nn
          table.get(prefix) match
            case some @ Some(_) => found = some
            case None => idx = prefix.lastIndexOf('.')
        found

  /** Actionable denial message for a symbol that is outside the allowlist. */
  def explainDenied(path: SymPath, safeMode: Boolean): Denial =
    val target = path.fullClassOrMember
    val pkg = path.pkg
    val owner = if path.ownerClass.nonEmpty then path.ownerClass else target

    // Specific high-signal symbols first
    if target == "java.lang.InterruptedException" || owner == "java.lang.InterruptedException" then
      Denial(
        "throwable-interrupted",
        "InterruptedException may not be used in agent code (throwing or catching it can defeat the interrupt/timeout)",
      )
    else if target == "java.lang.ThreadDeath" || owner == "java.lang.ThreadDeath" then
      Denial("throwable-threaddeath", "ThreadDeath is the sandbox stop signal and may not be used in agent code")
    else if target == "scala.annotation.nowarn" || owner == "scala.annotation.nowarn" then
      Denial(
        "nowarn",
        "@nowarn is forbidden: it would silence warnings the sandbox treats as errors, such as a non-local return",
      )
    else if target.startsWith("scala.annotation.unchecked") || target == "scala.unchecked" then
      Denial("cc-unsafe-annot", "unchecked annotations are forbidden in the sandbox")
    else if target == "scala.util.Properties" || target == "scala.util.PropertiesTrait" ||
      owner == "scala.util.Properties" || owner == "scala.util.PropertiesTrait"
    then
      Denial(
        "sys-properties",
        "scala.util.Properties is forbidden: it reads environment variables and system properties",
      )
    else if owner == "scala.util.control.Exception" || owner.startsWith("scala.util.control.Exception.") ||
      owner == "scala.util.control.Breaks" || owner.startsWith("scala.util.control.Breaks.") ||
      owner == "scala.util.control.NonLocalReturns" || owner.startsWith("scala.util.control.NonLocalReturns.") ||
      target == "scala.util.control.Exception" || target.startsWith("scala.util.control.Exception.") ||
      target == "scala.util.control.Breaks" || target.startsWith("scala.util.control.Breaks.") ||
      target == "scala.util.control.NonLocalReturns" || target.startsWith("scala.util.control.NonLocalReturns.")
    then
      Denial(
        "catch-helper",
        "scala.util.control.Exception, Breaks and NonLocalReturns are forbidden: they catch fatal errors, the stop signal or control throwables inside the library; use try/catch with a typed arm",
      )
    else if owner == "java.lang.System" then
      path.member match
        case "out" => Denial("io-system-out", "System.out is forbidden; use println")
        case "err" => Denial("io-system-err", "System.err is forbidden; use println")
        case "in" => Denial("io-system-in", "System.in is forbidden")
        case "exit" => Denial("sys-exit", "System.exit is forbidden")
        case "getenv" => Denial("sys-getenv", "System.getenv is forbidden")
        case "getProperty" | "getProperties" => Denial("sys-getprop", "System.getProperty is forbidden")
        case "setProperty" | "setProperties" | "clearProperty" =>
          Denial("sys-setprop", "System.setProperty is forbidden")
        case m if m.startsWith("load") => Denial("sys-load", "System.load/loadLibrary is forbidden")
        case _ =>
          Denial(
            "sys-system",
            s"java.lang.System.${path.member} is forbidden (only currentTimeMillis, nanoTime, and lineSeparator are allowed)",
          )
    else if target == "java.lang.ProcessBuilder" || owner == "java.lang.ProcessBuilder" ||
      target == "java.lang.Process" || owner == "java.lang.Process" ||
      target == "java.lang.ProcessHandle" || owner == "java.lang.ProcessHandle"
    then Denial("proc-builder", s"$target is forbidden; use exec")
    else if target == "java.lang.Runtime" || owner == "java.lang.Runtime" then
      Denial("proc-runtime", "java.lang.Runtime is forbidden; use exec")
    else if target == "java.lang.Thread" || owner == "java.lang.Thread" then
      Denial("sys-thread", s"Direct java.lang.Thread access ($target) is forbidden; use parallel")
    else if target == "java.lang.ClassLoader" || owner == "java.lang.ClassLoader" ||
      target.endsWith("ClassLoader") || owner.endsWith("ClassLoader")
    then Denial("classloader", s"ClassLoader access ($target) is forbidden")
    else if owner == "java.lang.Class" then
      Denial("reflect-class", s"Reflective Class access ($target) is forbidden")
    else if target == "scala.reflect.Selectable" || owner == "scala.reflect.Selectable" then
      Denial("reflect-selectable", "scala.reflect.Selectable (structural reflection) is forbidden")
    else if target == "scala.collection.mutable.StringBuilder" || owner == "scala.collection.mutable.StringBuilder" ||
      target == "java.lang.StringBuilder" || owner == "java.lang.StringBuilder" ||
      target == "java.lang.StringBuffer" || owner == "java.lang.StringBuffer"
    then
      Denial(
        "mutable-builder",
        "StringBuilder is mutable state that safe mode does not track; build the string with mkString or concatenation, or a local var over an immutable collection",
      )
    else if target == "scala.collection.mutable.Builder" || owner == "scala.collection.mutable.Builder" ||
      target.endsWith("Builder") && pkg.startsWith("scala.collection")
    then
      Denial(
        "mutable-builder",
        s"$target is mutable state that safe mode does not track; build collections with immutable combinators or a local var over an immutable collection",
      )
    else if pkg == "scala.collection.mutable" || pkg.startsWith("scala.collection.mutable.") then
      Denial(
        "mutable-collection",
        s"$target is not available in safe mode; use immutable collections or a local var over an immutable collection",
      )
    else if pkg == "java.util.stream" || pkg.startsWith("java.util.stream.") then
      Denial("mutable-state", s"$target is mutable one-shot state that safe mode does not track; use Scala collections")
    else if target == "java.util.regex.Matcher" || owner == "java.util.regex.Matcher" then
      Denial(
        "mutable-state",
        "java.util.regex.Matcher is mutable state that safe mode does not track; use scala.util.matching.Regex methods (findFirstIn, findAllIn, replaceAllIn)",
      )
    else if target == "scala.util.Random" || owner == "scala.util.Random" ||
      target == "java.util.Random" || owner == "java.util.Random" || pkg.startsWith("java.util.random")
    then Denial("mutable-state", s"$target is mutable RNG state that safe mode does not track")
    // Package-level categories
    else if pkg == "atc" || (pkg.startsWith("atc.") && pkg != "atc.lib" && !pkg.startsWith("atc.lib.")) then
      Denial("atc-host", s"application internals ($target) are not accessible")
    else if pkg == "java.io" || pkg.startsWith("java.io.") then
      Denial("file-io-java", s"Direct java.io access ($target) is forbidden; use the file API")
    else if pkg == "java.nio" || pkg.startsWith("java.nio.") then
      Denial("file-io-nio", s"Direct java.nio access ($target) is forbidden; use the file API")
    else if pkg == "scala.io" || pkg.startsWith("scala.io.") then
      Denial("file-io-scala", s"Direct scala.io access ($target) is forbidden; use the file API")
    else if pkg == "scala.sys.process" || pkg.startsWith("scala.sys.process.") then
      Denial("proc-scala", s"scala.sys.process ($target) is forbidden; use exec")
    else if pkg == "scala.sys" || pkg.startsWith("scala.sys.") then
      Denial("sys-scala", s"scala.sys ($target) is forbidden")
    else if pkg == "java.net" || pkg.startsWith("java.net.") then
      Denial("net-java", s"Direct java.net access ($target) is forbidden; use the http API")
    else if pkg == "javax.net" || pkg.startsWith("javax.net.") then
      Denial("net-javax", s"Direct javax.net access ($target) is forbidden; use the http API")
    else if pkg == "java.lang.reflect" || pkg.startsWith("java.lang.reflect.") then
      Denial("reflect-java", s"java.lang.reflect ($target) is forbidden")
    else if pkg == "scala.reflect.runtime" || pkg.startsWith("scala.reflect.runtime.") then
      Denial("reflect-scala", s"scala.reflect.runtime ($target) is forbidden")
    else if pkg == "java.lang.invoke" || pkg.startsWith("java.lang.invoke.") then
      Denial("jvm-invoke", s"java.lang.invoke ($target) is forbidden")
    else if pkg == "scala.runtime" || pkg.startsWith("scala.runtime.") then
      Denial(
        "scala-runtime",
        s"scala.runtime ($target) is the compiler's support code and may not be used in agent code"
      )
    else if pkg == "scala.caps.unsafe" || pkg.startsWith("scala.caps.unsafe.") then
      Denial("cc-unsafe-caps", s"caps.unsafe ($target) explicitly escapes capture checking")
    else if pkg == "scala.quoted" || pkg.startsWith("scala.quoted.") then
      Denial("scala-quoted", s"scala.quoted ($target) is forbidden")
    else if pkg == "dotty" || pkg.startsWith("dotty.") then
      Denial("dotty-tools", s"dotty ($target) is forbidden")
    else if pkg == "scala.tools" || pkg.startsWith("scala.tools.") then
      Denial("scala-tools", s"scala.tools ($target) is forbidden")
    else if pkg == "scala.concurrent" || pkg.startsWith("scala.concurrent.") ||
      pkg == "java.util.concurrent" || pkg.startsWith("java.util.concurrent.")
    then Denial("concurrency", s"Direct concurrency API ($target) is forbidden; use parallel")
    else if pkg == "jdk" || pkg.startsWith("jdk.") then
      Denial("jvm-jdk-internal", s"jdk internal access ($target) is forbidden")
    else if pkg == "sun" || pkg.startsWith("sun.") then
      Denial("jvm-sun", s"sun.* access ($target) is forbidden")
    else if pkg == "com.sun" || pkg.startsWith("com.sun.") then
      Denial("jvm-com-sun", s"com.sun.* access ($target) is forbidden")
    else if pkg == "scala.language" || pkg.startsWith("scala.language.") then
      Denial("language-import", "language imports are managed by the sandbox")
    else
      val modeNote = if safeMode then " in safe mode" else ""
      Denial("sandbox-disallowed", s"$target is not allowed$modeNote")

  /** Check whether an external (non-package) symbol is allowed by the sandbox policy. */
  def checkSymbol(sym: Symbol, safeMode: Boolean)(using Context): Option[Denial] =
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
      else if safeMode && isUntrackedMutableCollection(sym) then Some(explainDenied(path, safeMode))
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
      if MemberAllowlistBoth.contains(clsName) || MemberAllowlistMutableOnly.contains(clsName) then
        Some(
          Denial(
            if clsName == "java.lang.System" then "sys-system-import" else "sandbox-disallowed",
            s"Wildcard import/export of $clsName is forbidden; call only its permitted members explicitly",
          )
        )
      else checkSymbol(sym, safeMode)

  /** Whether `sym` is `@rejectSafe` (or owned by a `@rejectSafe` symbol). */
  private def rejectSafeDenial(sym: Symbol)(using Context): Option[Denial] =
    var cur = sym
    while cur.exists && !cur.is(Flags.Package) do
      cur.getAnnotation(defn.RejectSafeAnnot) match
        case Some(annot) =>
          val path = pathOf(sym)
          if path.fullClassOrMember.startsWith("atc.lib.Runtime") ||
            path.fullClassOrMember.startsWith("atc.lib.Derivations")
          then
            return Some(
              Denial(
                "atc-runtime",
                s"${path.fullClassOrMember} is internal to the sandbox and cannot be accessed from agent code",
              )
            )
          val reason = annot.argumentConstantString(0).filter(_.nonEmpty).getOrElse("it is tagged @rejectSafe")
          return Some(Denial("reject-safe", s"Cannot refer to ${path.fullClassOrMember}: $reason"))
        case None => ()
      cur = cur.owner
    None

  /** Whether `sym` is a class/object deriving from `scala.collection.mutable.Growable`
    * or `Shrinkable` (such as `VectorBuilder`, `HashMapBuilder`, `StringBuilder`). */
  private def isUntrackedMutableCollection(sym: Symbol)(using Context): Boolean =
    val cls =
      if sym.isClass then sym
      else if sym.is(Flags.ModuleVal) then sym.moduleClass
      else NoSymbol
    if !cls.exists then false
    else
      val growable = getClassIfDefined("scala.collection.mutable.Growable")
      val shrinkable = getClassIfDefined("scala.collection.mutable.Shrinkable")
      (growable.exists && cls.derivesFrom(growable)) || (shrinkable.exists && cls.derivesFrom(shrinkable))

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

    def assumeSafeClassAndModule(name: String, except: List[String] = Nil): Unit =
      for sym <- List(getClassIfDefined(name), getModuleIfDefined(name)) if sym.exists do
        val target = if sym.is(Flags.ModuleVal) then sym.moduleClass else sym
        addAssumeSafe(target)
        for exc <- except do
          for n <- List(exc.toTermName, exc.toTypeName) do
            target.info.member(n).alternatives.foreach(m => addRejectSafe(m.symbol))

    // 1. java.lang.System: ONLY the three pure time/separator static methods (NOT System itself!).
    val sysMod = getModuleIfDefined("java.lang.System")
    if sysMod.exists then
      val sysCls = sysMod.moduleClass
      for m <- List("currentTimeMillis", "nanoTime", "lineSeparator") do
        sysCls.info.member(m.toTermName).alternatives.foreach(alt => addAssumeSafe(alt.symbol))

    // 2. java.util.Base64 and its Encoder / Decoder (excluding I/O stream `wrap`).
    assumeSafeClassAndModule("java.util.Base64")
    assumeSafeClassAndModule("java.util.Base64$Encoder", except = List("wrap"))
    assumeSafeClassAndModule("java.util.Base64$Decoder", except = List("wrap"))

    // 3. java.nio.charset.StandardCharsets and read-only Charset.
    assumeSafeClassAndModule("java.nio.charset.StandardCharsets")
    assumeSafeClassAndModule(
      "java.nio.charset.Charset",
      except = List("newEncoder", "newDecoder", "encode", "decode", "availableCharsets"),
    )

    // 4. Pure Scala stdlib helpers missing `@assumeSafe` in 3.11 nightly.
    assumeSafeClassAndModule("scala.util.control.NonFatal")
