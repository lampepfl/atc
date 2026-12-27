package atc.sandbox

import dotty.tools.directives.UsingDirectivesParser
import dotty.tools.dotc.ast.{tpd, untpd}
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Contexts.{Context, ctx}
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Names.TermName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.TypeErasure
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.plugins.{PluginPhase, StandardPlugin}
import dotty.tools.dotc.report
import dotty.tools.dotc.util.SrcPos
import dotty.tools.repl.Parsed

import java.util.IdentityHashMap
import scala.collection.mutable

/** Lightweight pre-interpret gate on a [[Parsed]] REPL snippet.
  *
  * `ReplDriver.interpret` processes `//> using` directives and top-level
  * `language.*` imports *before* invoking the compiler pipeline. Running this
  * AST/directive check first stops directives from downloading dependencies or
  * mutating compiler settings while using the compiler's own parser and
  * directive extractor (no regex scanning over source text). */
object SandboxPreCheck:
  import SandboxPolicy.{Denial, RuleId}

  def check(parsed: Parsed)(using Context): Option[Denial] =
    val src = parsed.source.textContent()
    val hasUsingDirective =
      UsingDirectivesParser.extractLines(src).directiveLines.nonEmpty ||
        UsingDirectivesParser.parse(src).directives.nonEmpty
    if hasUsingDirective then
      Some(Denial(RuleId.DirectiveUsing, "//> using directives are forbidden"))
    else
      var found: Option[Denial] = None
      val traverser = new untpd.UntypedTreeTraverser:
        override def traverse(tree: untpd.Tree)(using Context): Unit =
          if found.isDefined then ()
          else
            tree match
              case untpd.Import(expr, _) =>
                if untpd.languageImport(expr).isDefined then
                  found = Some(Denial(RuleId.LanguageImport, "language imports are managed by the sandbox"))
                else if rootIdentStartsWithDollar(expr) then
                  found = Some(Denial(RuleId.DirectiveImport, "import $ directives are forbidden"))
                else ()
              case _ => traverseChildren(tree)
      parsed.trees.foreach(traverser.traverse)
      found

  private def rootIdentStartsWithDollar(tree: untpd.Tree): Boolean = tree match
    case untpd.Ident(name) => name.toString.startsWith("$")
    case untpd.Select(qual, _) => rootIdentStartsWithDollar(qual)
    case _ => false

/** In-process Scala 3 compiler plugin enforcing [[SandboxPolicy]] and catch
  * safety on every typed agent compilation unit before `posttyper`, inlining,
  * staging/splicing, and bytecode generation. */
final class SandboxPlugin(safeMode: Boolean, isActive: () => Boolean) extends StandardPlugin:
  val name: String = "atc-sandbox"
  val description: String = "Enforces ATC sandbox symbol allowlist and catch safety"

  override def initialize(options: List[String])(using Context): List[PluginPhase] =
    List(SandboxCheckPhase(safeMode, isActive))

private final class SandboxCheckPhase(safeMode: Boolean, isActive: () => Boolean) extends PluginPhase:
  override val phaseName: String = "atcSandbox"
  override val runsAfter: Set[String] = Set("collectTopLevelImports")
  override val runsBefore: Set[String] = Set("posttyper")

  private var extraSafeInstalled = false

  override def run(using Context): Unit =
    if safeMode && !extraSafeInstalled then
      SandboxPolicy.installExtraSafeRefs()
      extraSafeInstalled = true
    if isActive() then
      Checker(safeMode).traverse(ctx.compilationUnit.tpdTree)

private final class Checker(safeMode: Boolean)(using Context) extends tpd.TreeTraverser:
  import SandboxPolicy.{Denial, RuleId}

  private val reported = mutable.Set.empty[(Int, Int, String)]
  private val symCache = IdentityHashMap[Symbol, Option[Denial]]()
  private val cleanTypes = IdentityHashMap[Type, java.lang.Boolean]()

  private val errorClass: Symbol = defn.ErrorType.typeSymbol
  private val controlThrowableClass: Symbol = getClassIfDefined("scala.util.control.ControlThrowable")
  private val noStackTraceClass: Symbol = getClassIfDefined("scala.util.control.NoStackTrace")
  private val threadDeathClass: Symbol = getClassIfDefined("java.lang.ThreadDeath")
  private val interruptedExceptionClass: Symbol = getClassIfDefined("java.lang.InterruptedException")
  private val growableClass: Symbol =
    if safeMode then getClassIfDefined("scala.collection.mutable.Growable") else NoSymbol
  private val shrinkableClass: Symbol =
    if safeMode then getClassIfDefined("scala.collection.mutable.Shrinkable") else NoSymbol

  private val CatchAllDenial = Denial(
    RuleId.CatchAll,
    "A bare catch-all also catches fatal errors and the sandbox stop signal; catch a specific non-fatal type instead, e.g. case _: Exception",
  )
  private val CatchHandlerDenial = Denial(
    RuleId.CatchHandler,
    "The handler of `catch` must be written as `case` arms; a handler value (a PartialFunction) cannot be checked for catching fatal errors",
  )
  private val CatchExtractorDenial = Denial(
    RuleId.CatchExtractor,
    "A catch arm must be a typed pattern such as case e: IllegalStateException; an extractor or identifier pattern (case NonFatal(e), case Handler()) runs code that can match fatal errors and the sandbox stop signal",
  )
  private val CatchFatalDenial = Denial(
    RuleId.CatchFatal,
    "Catching Throwable/Error/a fatal error is forbidden; catch a specific non-fatal type instead, e.g. case _: Exception (or a RuntimeException subtype)",
  )
  private val CatchTypeParamDenial = Denial(
    RuleId.CatchTypeParam,
    "Catching a type parameter, abstract type member, or opaque/unreduced type (`case _: T`) is forbidden: it erases to its bound and can catch fatal errors; catch a specific non-fatal type instead",
  )

  private def deny(d: Denial, pos: SrcPos): Unit =
    val span = pos.span
    val key =
      if span.exists then (span.start, span.end, d.ruleId)
      else (-1, -1, d.ruleId)
    if reported.add(key) then report.error(d.formatted, pos)

  private def lookupSym(sym: Symbol): Option[Denial] =
    val cached = symCache.get(sym)
    if cached != null then cached
    else
      val result = SandboxPolicy.checkSymbol(sym, safeMode, growableClass, shrinkableClass)
      symCache.put(sym, result)
      result

  private def checkSym(sym: Symbol, pos: SrcPos): Unit =
    lookupSym(sym).foreach(deny(_, pos))

  /** Whether `tree` is a pure static qualifier chain (package/module/class path)
    * such as `java.lang.System` or `java.nio.charset.StandardCharsets`. */
  private def isStaticPrefix(tree: tpd.Tree): Boolean = tree match
    case id: tpd.Ident =>
      val s = id.symbol
      s.exists && (s.is(Flags.Package) || s.is(Flags.Module) || s.isClass)
    case sel: tpd.Select =>
      val s = sel.symbol
      s.exists && (s.is(Flags.Package) || s.is(Flags.Module) || s.isClass) && isStaticPrefix(sel.qualifier)
    case _ => false

  /** Whether a tree is compiler-synthesized boilerplate (e.g. `enum` companion
    * helpers generated by `Namer`/`Typer` before `posttyper`). Lambdas
    * (`isAnonymousFunction`) are user code and are NEVER skipped. */
  private def isCompilerBoilerplate(tree: tpd.MemberDef): Boolean =
    val sym = tree.symbol
    sym.exists && sym.is(Flags.Synthetic) && !sym.isAnonymousFunction && !sym.is(Flags.Module) &&
    (tree.span.isZeroExtent || sym.is(Flags.Bridge) || sym.is(Flags.Artifact))

  /** Recursively verify every external type referenced inside `tp` (including
    * dealiased targets, expression result types, union/intersection branches,
    * type arguments, and bounds). Clean, acyclic types free of source-local
    * annotations are cached for the current compilation unit. */
  private def checkType(tp: Type, pos: SrcPos): Unit =
    if tp == null || tp.eq(NoType) || tp.eq(NoPrefix) || tp.isError || cleanTypes.containsKey(tp) then return
    val visited = IdentityHashMap[Type, java.lang.Boolean]()

    def checkList(types: List[Type]): Boolean =
      var ok = true
      var rest = types
      while rest.nonEmpty do
        if !loop(rest.head) then ok = false
        rest = rest.tail
      ok

    // Returns true iff `t` and every reachable subtype is clean, acyclic, and free
    // of source-local annotations (and thus safe to cache in `cleanTypes`).
    def loop(t: Type): Boolean =
      if t == null || t.eq(NoType) || t.eq(NoPrefix) || t.isError then true
      else if cleanTypes.containsKey(t) then true
      else if visited.put(t, java.lang.Boolean.TRUE) != null then false
      else
        val cacheable = t match
          case FlexibleType(underlying) =>
            loop(underlying)
          case at: AnnotatedType =>
            val annTree = at.annot.tree
            val isLocal = annTree.span.exists && !annTree.span.isZeroExtent && annTree.source == ctx.source
            var ok = true
            if isLocal then
              val annotSym = at.annot.symbol
              if annotSym.exists then
                lookupSym(annotSym).foreach: d =>
                  deny(d, annTree.srcPos.orElse(pos))
                  ok = false
            val parentOk = loop(at.parent)
            !isLocal && ok && parentOk
          case at: AppliedType =>
            val dealiased = at.dealias
            if dealiased ne at then loop(dealiased)
            else
              val tyconOk = loop(at.tycon)
              val argsOk = checkList(at.args)
              tyconOk && argsOk
          case AndType(tp1, tp2) =>
            val ok1 = loop(tp1)
            val ok2 = loop(tp2)
            ok1 && ok2
          case OrType(tp1, tp2) =>
            val ok1 = loop(tp1)
            val ok2 = loop(tp2)
            ok1 && ok2
          case TypeBounds(lo, hi) =>
            val ok1 = loop(lo)
            val ok2 = loop(hi)
            ok1 && ok2
          case rt: RefinedType =>
            val ok1 = loop(rt.parent)
            val ok2 = loop(rt.refinedInfo)
            ok1 && ok2
          case rt: RecType =>
            loop(rt.parent)
          case mt: MatchType =>
            val norm = mt.normalized
            if (norm ne mt) && !norm.isInstanceOf[MatchType] then loop(norm)
            else
              val ok1 = loop(mt.bound)
              val ok2 = loop(mt.scrutinee)
              ok1 && ok2
          case ConstantType(Constant(cls: Type)) =>
            loop(cls)
          case tr: TermRef =>
            val sym = tr.termSymbol
            if sym.exists && !sym.is(Flags.Package) then
              lookupSym(sym) match
                case Some(d) =>
                  deny(d, pos)
                  false
                case None => true
            else true
          case tr: TypeRef =>
            val sym = tr.typeSymbol
            if sym.exists then
              var ok = true
              if !sym.is(Flags.TypeParam) && !sym.isAbstractOrParamType then
                lookupSym(sym).foreach: d =>
                  deny(d, pos)
                  ok = false
              if sym.isAliasType then
                val dealiased = tr.dealias
                if dealiased ne tr then
                  if !loop(dealiased) then ok = false
              else if sym.is(Flags.Opaque) && !SandboxPolicy.isUserDefined(sym) then
                val alias = sym.opaqueAlias
                if alias.exists then
                  if !loop(alias) then ok = false
              ok
            else true
          case pt: PolyType =>
            val paramsOk = checkList(pt.paramInfos)
            val resOk = loop(pt.resType)
            paramsOk && resOk
          case mt: MethodType =>
            val paramsOk = checkList(mt.paramInfos)
            val resOk = loop(mt.resType)
            paramsOk && resOk
          case tl: TypeLambda =>
            val paramsOk = checkList(tl.paramInfos)
            val resOk = loop(tl.resType)
            paramsOk && resOk
          case lr: LazyRef =>
            loop(lr.ref)
          case _ => true
        if cacheable then cleanTypes.put(t, java.lang.Boolean.TRUE)
        cacheable

    loop(tp)

  /** Check the result type of an evaluated expression (catches methods on
    * allowed owners whose return type is forbidden, e.g. `List.newBuilder`
    * returning `scala.collection.mutable.Builder`, `"abc".chars()` returning
    * `IntStream`, `Pattern.matcher` returning `Matcher`, `Regex.Match.matcher`,
    * or `Thread.getContextClassLoader` returning `ClassLoader`). */
  private def checkExprType(tree: tpd.Tree): Unit =
    val tp = tree.tpe
    if tp != null && tp.exists && !tp.isError then
      tp match
        case _: MethodicType => () // unapplied method/poly ref; checked at application site
        case _ => checkType(tp.widen, tree.srcPos)

  private def checkAnnotations(sym: Symbol, fallbackPos: SrcPos): Unit =
    if sym.exists then
      for ann <- sym.annotations do
        val span = ann.tree.span
        if span.exists && !span.isZeroExtent then
          val pos = ann.tree.srcPos.orElse(fallbackPos)
          checkSym(ann.symbol, pos)
          traverse(ann.tree)

  private def checkImportOrExport(tree: tpd.ImportOrExport): Unit =
    val expr = tree.expr
    val exprSym = expr.symbol
    if isLanguageRef(exprSym) then
      deny(Denial(RuleId.LanguageImport, "language imports are managed by the sandbox"), tree.srcPos)
      return
    if rootIdentStartsWithDollar(expr) then
      deny(Denial(RuleId.DirectiveImport, "import $ directives are forbidden"), tree.srcPos)
      return

    if !isStaticPrefix(expr) then traverse(expr)

    val pre = expr.tpe
    for sel <- tree.selectors do
      // Note: `sel.isUnimport` is `rename == WILDCARD`, which is ALSO true for
      // wildcard imports (`import foo.*`), so check `isWildcard` BEFORE `isUnimport`.
      if sel.isWildcard then
        SandboxPolicy.checkWildcardTarget(exprSym, safeMode).foreach(deny(_, tree.srcPos))
      else if sel.isUnimport then ()
      else
        val pos = sel.imported.srcPos.orElse(tree.srcPos)
        val termAlts = pre.member(sel.name).alternatives
        val typeAlts = pre.member(sel.name.toTypeName).alternatives
        val alts = termAlts ++ typeAlts
        if alts.isEmpty && exprSym.exists && exprSym.is(Flags.Package) then
          SandboxPolicy.checkPackageExplicit(exprSym, safeMode).foreach(deny(_, pos))
        else
          for alt <- alts do
            val s = alt.symbol
            if exprSym.exists && !exprSym.is(Flags.Package) &&
              s.owner != exprSym && s.owner != exprSym.moduleClass
            then checkSym(exprSym, pos)
            checkSym(s, pos)
            if s.isAliasType then checkType(s.typeRef.dealias, pos)
            else if s.isTerm && !s.is(Flags.Method) && !s.is(Flags.Package) then checkType(s.info, pos)

  private def isLanguageRef(sym: Symbol): Boolean =
    if !sym.exists then false
    else
      val p = SandboxPolicy.pathOf(sym)
      p.fullClassOrMember == "scala.language" || p.ownerClass == "scala.language" ||
      p.pkg == "scala.language" || p.pkg.startsWith("scala.language.")

  private def rootIdentStartsWithDollar(tree: tpd.Tree): Boolean = tree match
    case id: tpd.Ident => id.name.toString.startsWith("$")
    case sel: tpd.Select => rootIdentStartsWithDollar(sel.qualifier)
    case _ => false

  // ── `try / catch` safety ───────────────────────────────────────────────

  private def checkTry(tree: tpd.Try): Unit =
    traverse(tree.expr)
    for cdef <- tree.cases do
      checkCatchPattern(cdef.pat, cdef.srcPos)
      traverse(cdef.guard)
      traverse(cdef.body)
    traverse(tree.finalizer)

  /** Every `catch` arm must be a typed pattern matching a concrete non-fatal
    * class. Bare catch-alls, `PartialFunction` handlers, extractors (`NonFatal`,
    * custom `unapply`), and stable-identifier patterns are rejected. */
  private def checkCatchPattern(pat: tpd.Tree, fallbackPos: SrcPos): Unit = pat match
    case bind @ tpd.Bind(_, inner) =>
      inner match
        case id: tpd.Ident if id.name == nme.WILDCARD =>
          // `Typer` (`desugar.makeTryCase`) desugars `try f() catch handler` into
          // `Bind(nme.DEFAULT_EXCEPTION_NAME, Ident(_))`. Distinguish it from `case e =>`.
          if bind.name == nme.DEFAULT_EXCEPTION_NAME || (bind.symbol.exists && bind.symbol.is(Flags.Synthetic)) then
            deny(CatchHandlerDenial, pat.srcPos.orElse(fallbackPos))
          else deny(CatchAllDenial, pat.srcPos.orElse(fallbackPos))
        case _ =>
          checkCatchPattern(inner, pat.srcPos.orElse(fallbackPos))
    case id: tpd.Ident if id.name == nme.WILDCARD =>
      deny(CatchAllDenial, pat.srcPos.orElse(fallbackPos))
    case tpd.Typed(inner, tpt) =>
      val innerValid = inner match
        case id: tpd.Ident if id.name == nme.WILDCARD => true
        case _ => false
      if !innerValid then checkCatchPattern(inner, pat.srcPos.orElse(fallbackPos))
      val pos = tpt.srcPos.orElse(pat.srcPos).orElse(fallbackPos)
      checkCatchType(tpt.tpe, pos)
      // Also check any nested type arguments (e.g. `case _: List[java.io.File] =>`) without
      // double-reporting the outer caught class handled above.
      checkCatchTypeArguments(tpt.tpe, pos)
    case tpd.Alternative(alts) =>
      alts.foreach(checkCatchPattern(_, fallbackPos))
    case _ =>
      deny(CatchExtractorDenial, pat.srcPos.orElse(fallbackPos))

  /** Verify that a type caught by `case _: T` cannot match `Error`, `ThreadDeath`,
    * `InterruptedException`, or `ControlThrowable` at runtime — resolving aliases,
    * opaque types, match types, unions, intersections, refinements, and abstract
    * or parametric types through the compiler's own type system. */
  private def checkCatchType(tp: Type, pos: SrcPos): Unit =
    val visited = IdentityHashMap[Type, java.lang.Boolean]()

    def classify(t: Type): Option[Denial] =
      if t == null || t.eq(NoType) || t.isError then None
      else if visited.put(t, java.lang.Boolean.TRUE) != null then Some(CatchTypeParamDenial)
      else
        t match
          case FlexibleType(underlying) => classify(underlying)
          case at: AnnotatedType => classify(at.parent)
          case OrType(t1, t2) => classify(t1).orElse(classify(t2))
          case AndType(t1, t2) =>
            // Neither branch may violate symbol policy, and at least one branch must narrow
            // the runtime `isInstanceOf` test to a concrete non-fatal class.
            val d1 = classify(t1)
            val d2 = classify(t2)
            def isNarrowable(d: Denial): Boolean =
              d.ruleId == RuleId.CatchFatal || d.ruleId == RuleId.CatchTypeParam
            d1.filterNot(isNarrowable)
              .orElse(d2.filterNot(isNarrowable))
              .orElse(if d1.isEmpty || d2.isEmpty then None else d1)
          case rt: RefinedType => classify(rt.parent)
          case rt: RecType => classify(rt.parent)
          case at: AppliedType =>
            val dealiased = at.dealias
            if dealiased ne at then classify(dealiased)
            else classify(at.tycon)
          case mt: MatchType =>
            val norm = mt.normalized
            if (norm ne mt) && !norm.isInstanceOf[MatchType] then classify(norm)
            else Some(CatchTypeParamDenial)
          case _: TypeParamRef =>
            Some(CatchTypeParamDenial)
          case tr: TypeRef =>
            val sym = tr.typeSymbol
            if !sym.exists then Some(CatchTypeParamDenial)
            else if sym.is(Flags.Opaque) then
              val alias = sym.opaqueAlias
              if alias.exists then classify(alias) else Some(CatchTypeParamDenial)
            else if sym.isAliasType then
              val dealiased = tr.dealias
              if dealiased ne tr then classify(dealiased) else Some(CatchTypeParamDenial)
            else if sym.is(Flags.TypeParam) || sym.isAbstractOrParamType || !sym.isClass then
              Some(CatchTypeParamDenial)
            else classifyConcreteClass(sym)
          case lr: LazyRef => classify(lr.ref)
          case _ => Some(CatchTypeParamDenial)

    def classifyConcreteClass(sym: Symbol): Option[Denial] =
      if interruptedExceptionClass.exists && sym.derivesFrom(interruptedExceptionClass) then
        Some(SandboxPolicy.explainDenied(SandboxPolicy.pathOf(sym), safeMode))
      else if threadDeathClass.exists && sym.derivesFrom(threadDeathClass) then
        Some(SandboxPolicy.explainDenied(SandboxPolicy.pathOf(sym), safeMode))
      else if sym == defn.NothingClass || sym == defn.NullClass then None
      else
        val catchesFatalSuper = (errorClass.exists && errorClass.derivesFrom(sym)) ||
          (controlThrowableClass.exists && controlThrowableClass.derivesFrom(sym)) ||
          (threadDeathClass.exists && threadDeathClass.derivesFrom(sym)) ||
          (noStackTraceClass.exists && sym == noStackTraceClass)
        val catchesFatalSub = (errorClass.exists && sym.derivesFrom(errorClass)) ||
          (controlThrowableClass.exists && sym.derivesFrom(controlThrowableClass))
        // Under `-language:experimental.captureChecking`, `{}` parses as `scala.caps.CapSet`,
        // and erased/capability marker traits do not constrain the runtime exception type.
        val isCapOrErased =
          sym == defn.Caps_CapSet || sym == defn.Caps_Capability ||
            SandboxPolicy.pathOf(sym).pkg == "scala.caps" || sym.is(Flags.Erased)
        if catchesFatalSuper || catchesFatalSub || isCapOrErased then Some(CatchFatalDenial)
        else lookupSym(sym)

    val denial = classify(tp).orElse:
      // Defense in depth: verify the JVM-erased type that the `catch` bytecode will test.
      val erased = TypeErasure.erasure(tp).classSymbol
      if erased.exists && erased != defn.NothingClass && erased != defn.NullClass &&
        ((errorClass.exists && errorClass.derivesFrom(erased)) ||
          (controlThrowableClass.exists && controlThrowableClass.derivesFrom(erased)) ||
          (threadDeathClass.exists && threadDeathClass.derivesFrom(erased)))
      then Some(CatchFatalDenial)
      else None
    denial.foreach(deny(_, pos))

  /** Check type arguments, annotations, and refinements of a caught type
    * (e.g. `case _: List[java.io.File]`) without re-checking the outer caught class
    * already verified by [[checkCatchType]]. */
  private def checkCatchTypeArguments(tp: Type, pos: SrcPos): Unit = tp match
    case at: AnnotatedType =>
      val annTree = at.annot.tree
      if annTree.span.exists && !annTree.span.isZeroExtent && annTree.source == ctx.source then
        val annotSym = at.annot.symbol
        if annotSym.exists then checkSym(annotSym, annTree.srcPos.orElse(pos))
      checkCatchTypeArguments(at.parent, pos)
    case _ =>
      tp.dealias match
        case AppliedType(_, args) => args.foreach(checkType(_, pos))
        case OrType(t1, t2) =>
          checkCatchTypeArguments(t1, pos)
          checkCatchTypeArguments(t2, pos)
        case AndType(t1, t2) =>
          checkCatchTypeArguments(t1, pos)
          checkCatchTypeArguments(t2, pos)
        case rt: RefinedType =>
          checkType(rt.refinedInfo, pos)
          checkCatchTypeArguments(rt.parent, pos)
        case _ => ()

  // ── Tree traversal ─────────────────────────────────────────────────────

  override def traverse(tree: tpd.Tree)(using Context): Unit = tree match
    case _: tpd.EmptyTree.type => ()

    case tree: tpd.ImportOrExport =>
      checkImportOrExport(tree)

    case tree: tpd.Try =>
      checkTry(tree)

    case tpd.Inlined(call, bindings, _) =>
      // Check what the user wrote and any bound arguments; skip expansions of
      // trusted library `inline` definitions (matching `SafeRefs`).
      traverse(call)
      bindings.foreach(traverse)
      checkExprType(tree)

    case _: tpd.Quote | _: tpd.Splice =>
      deny(Denial(RuleId.ScalaQuoted, "Quotes and splices (scala.quoted) are forbidden"), tree.srcPos)

    case tree: tpd.TypeApply =>
      val sym = tree.symbol
      if sym == defn.Any_asInstanceOf || sym == defn.Any_typeCast then
        deny(Denial(RuleId.CastEscape, ".asInstanceOf is forbidden"), tree.srcPos)
        // Still traverse receiver and type arguments for other violations.
        tree.fun match
          case sel: tpd.Select => traverse(sel.qualifier)
          case _ => ()
        tree.args.foreach(traverse)
      else
        traverseChildren(tree)
        checkSym(sym, tree.srcPos)
        checkExprType(tree)

    case tree: tpd.New =>
      val tpt = tree.tpt
      checkType(tpt.tpe, tree.srcPos)
      traverse(tpt)

    case tree: tpd.Select =>
      val sym = tree.symbol
      if sym == defn.Any_asInstanceOf || sym == defn.Any_typeCast then
        deny(Denial(RuleId.CastEscape, ".asInstanceOf is forbidden"), tree.srcPos)
        traverse(tree.qualifier)
      else
        // Traverse non-static qualifiers FIRST so chained accesses report the root
        // cause (e.g. `System.out.println` reports `[io-system-out]` on `System.out`
        // rather than `[file-io-java]` on `PrintStream.println`).
        if !isStaticPrefix(tree.qualifier) then traverse(tree.qualifier)
        else
          val qualSym = tree.qualifier.symbol
          if qualSym.exists && !qualSym.is(Flags.Package) && sym.exists &&
            sym.owner != qualSym && sym.owner != qualSym.moduleClass
          then checkSym(qualSym, tree.qualifier.srcPos.orElse(tree.srcPos))
        if sym.exists && !sym.is(Flags.Package) then checkSym(sym, tree.srcPos)
        checkExprType(tree)

    case tree: tpd.Literal =>
      tree.const.value match
        case tp: Type => checkType(tp, tree.srcPos)
        case _ => ()

    case tree: tpd.Ident =>
      val sym = tree.symbol
      if sym.exists && !sym.is(Flags.Package) then
        checkSym(sym, tree.srcPos)
        checkExprType(tree)

    case tree: tpd.Apply =>
      traverseChildren(tree)
      checkExprType(tree)

    case tree: tpd.Annotated =>
      checkSym(tree.annot.symbol, tree.annot.srcPos.orElse(tree.srcPos))
      traverse(tree.annot)
      traverse(tree.arg)

    case tree: tpd.TypeTree =>
      // Check explicit and inferred types (catches `val sb: StringBuilder = null`,
      // `val p: PropertiesTrait = null`, `trait T extends PropertiesTrait`, etc.).
      if tree.tpe != null && tree.tpe.exists then checkType(tree.tpe, tree.srcPos)

    case tree: tpd.MemberDef =>
      if isCompilerBoilerplate(tree) then ()
      else
        checkAnnotations(tree.symbol, tree.srcPos)
        tree match
          case vd: tpd.ValDef if vd.tpt.span.isZeroExtent =>
            // Traverse RHS before an inferred (zero-extent) type tree so errors on
            // the expression itself win over the REPL's inferred `val resN` type.
            val before = reported.size
            traverse(vd.rhs)
            if reported.size == before then traverse(vd.tpt)
          case dd: tpd.DefDef if dd.tpt.span.isZeroExtent =>
            dd.paramss.foreach(_.foreach(traverse))
            val before = reported.size
            traverse(dd.rhs)
            if reported.size == before then traverse(dd.tpt)
          case _ =>
            traverseChildren(tree)

    case _ =>
      traverseChildren(tree)
