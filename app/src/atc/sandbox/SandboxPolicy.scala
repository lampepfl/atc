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
object SandboxPolicy extends SandboxPolicyTables:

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
