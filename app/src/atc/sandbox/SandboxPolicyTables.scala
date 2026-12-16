package atc.sandbox

/** Declarative allowlist and denylist tables mixed into [[SandboxPolicy]].
  *
  * Kept separate from symbol resolution and explanation logic so policy rules can be
  * audited and updated in one place. */
private[sandbox] trait SandboxPolicyTables:
  this: SandboxPolicy.type =>

  /** Packages whose members are allowed by default in BOTH modes (subject to
    * per-class / per-member exclusions below). */
  protected val AllowedPackagesBoth: Set[String] = Set(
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
  protected val AllowedPackagesMutable: Set[String] = Set(
    "scala.collection.mutable",
    "java.util.stream",
  )

  /** Packages where only a curated set of classes is allowed (wildcard imports
    * of these packages are allowed in source code since every referenced member
    * is still verified individually). */
  protected val PartiallyAllowedPackagesBoth: Set[String] = Set(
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
  protected val AllowedClassesBoth: Set[String] = Set(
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
  protected val AllowedClassesMutable: Set[String] = Set(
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
  protected val DeniedClassesBoth: Map[String, Denial] = Map(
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
  protected val DeniedClassesSafeOnly: Map[String, Denial] = Map(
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
  protected val MemberAllowlistBoth: Map[String, Set[String]] = Map(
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

  protected val MemberAllowlistMutableOnly: Map[String, Set[String]] = Map(
    "java.lang.Thread" -> Set("currentThread", "getName", "threadId", "getId"),
  )

  /** Members forbidden on otherwise-allowed classes in BOTH modes. */
  protected val DeniedMembersBoth: Map[String, Map[String, Denial]] = Map(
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
  protected val DeniedMembersSafeOnly: Map[String, Map[String, Denial]] = Map(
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
