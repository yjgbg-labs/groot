package groot

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import framework.rpc.CommandsScope
import groot.core.config.ConfigRegistry
import java.nio.file.{Files, InvalidPathException, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.quoted.*

object ModuleMacros:
  /** Discover all top-level module `object`s extending `M` under `groot` (excluding `groot.core`) at compile time. */
  inline def discover[M]: Vector[M] = ${ discoverImpl[M] }

  /** Auto-discover all `GrootModule`s under `groot` (excluding `groot.core`), resolve their `In` -> `Out` DAG against
    * `seeds` at compile time, acquire services in topological order (releasing in reverse topological order),
    * and return their mounted route registrars.
    */
  inline def assemble[Seeds](seeds: Seeds)(using reg: ConfigRegistry): Resource[IO, Vector[CommandsScope ?=> Unit]] =
    ${ assembleImpl[Seeds]('seeds, 'reg) }

  /** Wire an explicit tuple of `GrootModule`s against `seeds` at compile time (useful for isolated DAG tests). */
  inline def wire[Modules <: Tuple, Seeds](
      inline modules: Modules,
      seeds: Seeds
  )(using reg: ConfigRegistry): Resource[IO, Vector[CommandsScope ?=> Unit]] =
    ${ wireImpl[Modules, Seeds]('modules, 'seeds, 'reg) }

  private enum PackKind:
    case UnitVal
    case EmptyTupleVal
    case SingleVal
    case TupleVal

  private enum InputRef:
    case Seed(proj: Option[(Int, Int)], elemType: Type[?])
    case ModuleOut(providerIdx: Int, providerOutType: Type[?], proj: Option[(Int, Int)], elemType: Type[?])

  private final case class CompiledStep(
      idx: Int,
      fullName: String,
      modExpr: Expr[Any],
      inType: Type[?],
      outType: Type[?],
      packKind: PackKind,
      inputs: List[InputRef]
  )

  private def scanDiscoveredSymbols(using Quotes)(targetTpe: quotes.reflect.TypeRepr): Vector[quotes.reflect.Symbol] =
    import quotes.reflect.*

    val rootPkgName = "groot"
    val corePrefix = "groot.core"
    def isCorePkg(name: String): Boolean = name == corePrefix || name.startsWith(s"$corePrefix.")

    val pkgNames = mutable.LinkedHashSet[String](rootPkgName)
    val rawSourcePath = Position.ofMacroExpansion.sourceFile.path
    val sourcePathOpt =
      try Option(rawSourcePath).filter(_.nonEmpty).map(Path.of(_)).filter(Files.isRegularFile(_))
      catch case _: InvalidPathException => None

    sourcePathOpt.foreach { expansionFile =>
      val parentDir = expansionFile.toAbsolutePath.normalize().getParent
      if parentDir != null && Files.isDirectory(parentDir) then
        val stream = Files.list(parentDir)
        try
          stream
            .iterator()
            .asScala
            .filter(Files.isDirectory(_))
            .map(_.getFileName.toString)
            .filter(name => name != "core" && name.matches("[A-Za-z_][A-Za-z0-9_]*"))
            .toVector
            .sorted
            .foreach(sub => pkgNames += s"$rootPkgName.$sub")
        finally stream.close()
    }

    def collectSubpackages(pkgSym: Symbol): Unit =
      if pkgSym != Symbol.noSymbol then
        pkgSym.declarations.foreach { sym =>
          if sym.flags.is(Flags.Package) then
            val full = sym.fullName
            if !isCorePkg(full) && pkgNames.add(full) then collectSubpackages(sym)
        }

    collectSubpackages(Symbol.requiredPackage(rootPkgName))

    val byName = mutable.Map.empty[String, Symbol]
    pkgNames.toVector.sorted.foreach { pkgName =>
      val pkgSym =
        try Symbol.requiredPackage(pkgName)
        catch case _: Throwable => Symbol.noSymbol
      if pkgSym != Symbol.noSymbol then
        pkgSym.declarations.foreach { sym =>
          if sym.isTerm && sym.flags.is(Flags.Module) &&
            !sym.flags.is(Flags.Private) && !sym.flags.is(Flags.Protected) && !sym.flags.is(Flags.Synthetic)
          then
            val ref = Ref(sym)
            if ref.tpe <:< targetTpe then
              byName.getOrElseUpdate(sym.fullName, sym)
        }
    }

    val sorted = byName.toVector.sortBy(_._1).map(_._2)
    if sorted.isEmpty then
      report.errorAndAbort(s"No module objects extending ${targetTpe.show} discovered under package '$rootPkgName'")
    sorted

  private def discoverImpl[M: Type](using Quotes): Expr[Vector[M]] =
    import quotes.reflect.*
    val syms = scanDiscoveredSymbols(TypeRepr.of[M])
    val listExpr = Expr.ofList(syms.map(s => Ref(s).asExprOf[M]).toList)
    '{ $listExpr.toVector }

  private def assembleImpl[Seeds: Type](
      seeds: Expr[Seeds],
      reg: Expr[ConfigRegistry]
  )(using Quotes): Expr[Resource[IO, Vector[CommandsScope ?=> Unit]]] =
    import quotes.reflect.*
    val syms = scanDiscoveredSymbols(TypeRepr.of[GrootModule[?, ?]])
    val rawCandidates = syms.map { sym =>
      val ref = Ref(sym)
      (sym.fullName, ref.tpe, ref.asExpr)
    }
    compileGraph[Seeds](rawCandidates, seeds, reg)

  private def wireImpl[Modules: Type, Seeds: Type](
      modules: Expr[Modules],
      seeds: Expr[Seeds],
      reg: Expr[ConfigRegistry]
  )(using Quotes): Expr[Resource[IO, Vector[CommandsScope ?=> Unit]]] =
    import quotes.reflect.*

    def unwrapInlined(t: Term): Term = t match
      case Inlined(_, Nil, inner) => unwrapInlined(inner)
      case Block(Nil, inner)      => unwrapInlined(inner)
      case other                  => other

    val unwrapped = unwrapInlined(modules.asTerm)
    val modElemsOpt: Option[Vector[(String, TypeRepr, Expr[Any])]] = unwrapped match
      case Apply(_, args) if unwrapped.tpe.typeSymbol.fullName.startsWith("scala.Tuple") =>
        Some(args.toVector.zipWithIndex.map { (arg, i) =>
          val clean = unwrapInlined(arg)
          val label =
            if clean.symbol != Symbol.noSymbol && clean.symbol.flags.is(Flags.Module) then clean.symbol.fullName
            else s"module[$i](${clean.tpe.show})"
          (label, clean.tpe, clean.asExpr)
        })
      case _ => None

    modElemsOpt match
      case Some(candidates) =>
        if candidates.isEmpty then
          '{ Resource.pure[IO, Vector[CommandsScope ?=> Unit]](Vector.empty) }
        else
          compileGraph[Seeds](candidates, seeds, reg)
      case None =>
        '{
          val modsVal: Modules = $modules
          ${ wireProjectedImpl[Modules, Seeds]('modsVal, seeds, reg) }
        }

  private def wireProjectedImpl[Modules: Type, Seeds: Type](
      modsVal: Expr[Modules],
      seeds: Expr[Seeds],
      reg: Expr[ConfigRegistry]
  )(using Quotes): Expr[Resource[IO, Vector[CommandsScope ?=> Unit]]] =
    import quotes.reflect.*
    val elems = flattenTupleTypes(TypeRepr.of[Modules]).getOrElse {
      report.errorAndAbort(s"ModuleMacros.wire expects a tuple of GrootModule instances, got ${TypeRepr.of[Modules].show}")
    }
    if elems.isEmpty then '{ Resource.pure[IO, Vector[CommandsScope ?=> Unit]](Vector.empty) }
    else
      val arity = elems.size
      val candidates = elems.toVector.zipWithIndex.map { (tpe, i) =>
        val projExpr = projectExpr(modsVal, Some((i, arity)), tpe.asType)
        (s"module[$i](${tpe.show})", tpe, projExpr)
      }
      compileGraph[Seeds](candidates, seeds, reg)

  private def tupleArityOf(using Quotes)(sym: quotes.reflect.Symbol): Option[Int] =
    val fn = sym.fullName
    if fn.startsWith("scala.Tuple") then fn.stripPrefix("scala.Tuple").toIntOption.filter(n => n >= 1 && n <= 22)
    else None

  private def flattenTupleTypes(using Quotes)(t: quotes.reflect.TypeRepr): Option[List[quotes.reflect.TypeRepr]] =
    import quotes.reflect.*
    val consSym = Symbol.requiredClass("scala.*:")
    val d = t.dealias.simplified
    if d =:= TypeRepr.of[EmptyTuple] then Some(Nil)
    else
      d match
        case AppliedType(tycon, args) if tupleArityOf(tycon.typeSymbol).isDefined =>
          Some(args.map(_.dealias.simplified))
        case AppliedType(tycon, List(head, tail)) if tycon.typeSymbol == consSym =>
          def loop(cur: TypeRepr, acc: List[TypeRepr]): List[TypeRepr] =
            cur.dealias.simplified match
              case AppliedType(tc, List(h, tl)) if tc.typeSymbol == consSym =>
                loop(tl, h.dealias.simplified :: acc)
              case end if end =:= TypeRepr.of[EmptyTuple] =>
                acc.reverse
              case other =>
                (other :: acc).reverse
          Some(loop(tail, List(head.dealias.simplified)))
        case _ => None

  private def compileGraph[Seeds: Type](using Quotes)(
      rawModules: Vector[(String, quotes.reflect.TypeRepr, Expr[Any])],
      seeds: Expr[Seeds],
      reg: Expr[ConfigRegistry]
  ): Expr[Resource[IO, Vector[CommandsScope ?=> Unit]]] =
    import quotes.reflect.*

    val gmSym = TypeRepr.of[GrootModule[?, ?]].typeSymbol
    val cfgSym = TypeRepr.of[Configured[?, ?]].typeSymbol
    val anyCfgTpe = TypeRepr.of[AnyConfigured]

    val forbiddenDepTypes = List(
      TypeRepr.of[Any],
      TypeRepr.of[AnyRef],
      TypeRepr.of[Matchable],
      TypeRepr.of[Product],
      TypeRepr.of[Serializable],
      TypeRepr.of[Nothing],
      TypeRepr.of[Null],
      TypeRepr.of[Unit],
      TypeRepr.of[EmptyTuple]
    )

    def validateRequestedType(ownerLabel: String, req: TypeRepr): Unit =
      if forbiddenDepTypes.exists(req =:= _) then
        report.errorAndAbort(s"Invalid overly-broad or empty dependency type '${req.show}' in $ownerLabel")

    def unpackExported(tpe: TypeRepr): List[(TypeRepr, Option[(Int, Int)])] =
      val d = tpe.dealias.simplified
      if d =:= TypeRepr.of[Unit] || d =:= TypeRepr.of[EmptyTuple] then Nil
      else
        flattenTupleTypes(d) match
          case Some(elems) =>
            val arity = elems.size
            elems.zipWithIndex.flatMap { (e, idx) =>
              if e =:= TypeRepr.of[Unit] || e =:= TypeRepr.of[EmptyTuple] then Nil
              else List((e, Some((idx, arity))))
            }
          case None =>
            List((d, None))

    def unpackInputSpec(ownerLabel: String, inTpe: TypeRepr): (PackKind, List[TypeRepr]) =
      val d = inTpe.dealias.simplified
      if d =:= TypeRepr.of[Unit] then (PackKind.UnitVal, Nil)
      else if d =:= TypeRepr.of[EmptyTuple] then (PackKind.EmptyTupleVal, Nil)
      else
        flattenTupleTypes(d) match
          case Some(elems) =>
            if elems.isEmpty then (PackKind.EmptyTupleVal, Nil)
            else
              elems.foreach(validateRequestedType(ownerLabel, _))
              (PackKind.TupleVal, elems)
          case None =>
            validateRequestedType(ownerLabel, d)
            (PackKind.SingleVal, List(d))

    final case class ProviderEntry(
        sourceLabel: String,
        moduleIdx: Option[Int],
        tpe: TypeRepr,
        proj: Option[(Int, Int)]
    )

    final case class RawNode(
        idx: Int,
        fullName: String,
        modExpr: Expr[Any],
        inTpe: TypeRepr,
        outTpe: TypeRepr,
        packKind: PackKind,
        reqTypes: List[TypeRepr]
    )

    // 1. Check duplicate `Configured["key", ...]` keys at compile time
    val seenConfigKeys = mutable.Map.empty[String, String]
    rawModules.foreach { (fullName, modTpe, _) =>
      if modTpe <:< anyCfgTpe then
        modTpe.baseType(cfgSym) match
          case AppliedType(_, List(ConstantType(StringConstant(key)), _)) =>
            if !key.matches("[A-Za-z][A-Za-z0-9_-]*") then
              report.errorAndAbort(s"Invalid config section key '$key' on $fullName (must match [A-Za-z][A-Za-z0-9_-]*)")
            seenConfigKeys.get(key) match
              case Some(prev) =>
                report.errorAndAbort(s"Duplicate Configured section key '$key' declared by both $prev and $fullName")
              case None =>
                seenConfigKeys(key) = fullName
          case _ => ()
    }

    // 2. Collect all providers (Bootstrap Seeds + Module `Out` types) and reject duplicates
    val providers = mutable.ArrayBuffer.empty[ProviderEntry]

    def registerProvider(entry: ProviderEntry): Unit =
      providers.find(_.tpe =:= entry.tpe) match
        case Some(existing) =>
          report.errorAndAbort(
            s"Duplicate dependency provider for ${entry.tpe.show}: provided by both ${existing.sourceLabel} and ${entry.sourceLabel}"
          )
        case None =>
          providers += entry

    val seedTpe = TypeRepr.of[Seeds].dealias.simplified
    unpackExported(seedTpe).foreach { (elemTpe, proj) =>
      registerProvider(ProviderEntry("bootstrap seeds", None, elemTpe, proj))
    }

    val nodes: Vector[RawNode] = rawModules.zipWithIndex.map { case ((fullName, modTpe, modExpr), idx) =>
      if !(modTpe <:< TypeRepr.of[GrootModule[?, ?]]) then
        report.errorAndAbort(s"$fullName (${modTpe.show}) does not extend GrootModule")
      val (inTpe, outTpe) = modTpe.baseType(gmSym) match
        case AppliedType(_, List(i, o)) => (i.dealias.simplified, o.dealias.simplified)
        case other =>
          report.errorAndAbort(s"Cannot extract GrootModule[In, Out] type arguments from $fullName: ${other.show}")

      val (packKind, reqTypes) = unpackInputSpec(fullName, inTpe)
      unpackExported(outTpe).foreach { (exportedTpe, proj) =>
        registerProvider(ProviderEntry(fullName, Some(idx), exportedTpe, proj))
      }
      RawNode(idx, fullName, modExpr, inTpe, outTpe, packKind, reqTypes)
    }

    // 3. Resolve every module's `In` dependencies against registered providers
    val resolvedInputs = Array.ofDim[List[InputRef]](nodes.size)
    val depEdges = Array.fill(nodes.size)(Set.empty[Int])

    nodes.foreach { node =>
      val refs = node.reqTypes.map { reqTpe =>
        val exact = providers.filter(_.tpe =:= reqTpe).toVector
        val chosen: ProviderEntry =
          if exact.size == 1 then exact.head
          else
            val subMatches = providers.filter(p => p.tpe <:< reqTpe).toVector
            if subMatches.size == 1 then subMatches.head
            else if subMatches.size > 1 then
              val candidatesStr = subMatches.map(p => s"${p.sourceLabel} (${p.tpe.show})").mkString(", ")
              report.errorAndAbort(s"Ambiguous dependency ${reqTpe.show} required by ${node.fullName}: matched $candidatesStr")
            else
              report.errorAndAbort(
                s"Missing dependency ${reqTpe.show} required by ${node.fullName}: no GrootModule or bootstrap seed provides it"
              )

        chosen.moduleIdx match
          case Some(selfIdx) if selfIdx == node.idx =>
            report.errorAndAbort(s"Module ${node.fullName} cannot depend on its own output ${reqTpe.show}")
          case Some(depIdx) =>
            depEdges(node.idx) += depIdx
            InputRef.ModuleOut(depIdx, nodes(depIdx).outTpe.asType, chosen.proj, chosen.tpe.asType)
          case None =>
            InputRef.Seed(chosen.proj, chosen.tpe.asType)
      }
      resolvedInputs(node.idx) = refs
    }

    // 4. Deterministic Kahn topological sort (ties broken alphabetically by `fullName`)
    val inDegree = Array.tabulate(nodes.size)(i => depEdges(i).size)
    val dependents = Array.fill(nodes.size)(mutable.ArrayBuffer.empty[Int])
    for i <- nodes.indices; dep <- depEdges(i) do dependents(dep) += i

    given Ordering[Int] = Ordering.by[Int, (String, Int)](i => (nodes(i).fullName, i)).reverse
    val ready = mutable.PriorityQueue.empty[Int]
    for i <- nodes.indices if inDegree(i) == 0 do ready.enqueue(i)

    val topoIndices = Vector.newBuilder[Int]
    var visitedCount = 0
    while ready.nonEmpty do
      val u = ready.dequeue()
      topoIndices += u
      visitedCount += 1
      dependents(u).foreach { v =>
        inDegree(v) -= 1
        if inDegree(v) == 0 then ready.enqueue(v)
      }

    if visitedCount < nodes.size then
      val remaining = nodes.indices.filter(inDegree(_) > 0).toSet
      val cyclePath = findCycle(remaining, i => depEdges(i).filter(remaining.contains).toVector.sortBy(nodes(_).fullName))
      val renderedCycle = cyclePath.map(nodes(_).fullName).mkString(" -> ")
      report.errorAndAbort(s"Circular GrootModule dependency detected: $renderedCycle")

    val steps: List[CompiledStep] = topoIndices.result().toList.map { idx =>
      val n = nodes(idx)
      CompiledStep(
        idx = n.idx,
        fullName = n.fullName,
        modExpr = n.modExpr,
        inType = n.inTpe.asType,
        outType = n.outTpe.asType,
        packKind = n.packKind,
        inputs = resolvedInputs(idx)
      )
    }

    '{
      val seedVal: Seeds = $seeds
      val regVal: ConfigRegistry = $reg
      Resource.eval(IO((new Array[Any](${ Expr(nodes.size) }), new Array[CommandsScope ?=> Unit](${ Expr(nodes.size) })))).flatMap {
        (slots, routeSlots) =>
          val stepResources: List[Resource[IO, Unit]] =
            ${ emitFlatSteps(steps, 'seedVal, 'regVal, 'slots, 'routeSlots) }
          stepResources.traverse_(identity).map(_ => routeSlots.toVector)
      }
    }

  private def findCycle(remaining: Set[Int], nexts: Int => Vector[Int]): Vector[Int] =
    val state = mutable.Map.empty[Int, Int] // 1 = visiting, 2 = done
    val stack = mutable.ArrayBuffer.empty[Int]
    var found: Option[Vector[Int]] = None

    def dfs(u: Int): Unit =
      if found.isEmpty then
        state(u) = 1
        stack += u
        nexts(u).foreach { v =>
          if found.isEmpty then
            state.getOrElse(v, 0) match
              case 1 =>
                val startPos = stack.indexOf(v)
                found = Some(stack.slice(startPos, stack.size).toVector :+ v)
              case 0 =>
                dfs(v)
              case _ => ()
        }
        stack.remove(stack.size - 1)
        state(u) = 2

    remaining.toVector.sorted.foreach { n =>
      if found.isEmpty && state.getOrElse(n, 0) == 0 then dfs(n)
    }
    found.getOrElse(remaining.toVector)

  private def projectExpr(
      base: Expr[Any],
      proj: Option[(Int, Int)],
      elemType: Type[?]
  )(using Quotes): Expr[Any] =
    import quotes.reflect.*
    proj match
      case None => base
      case Some((idx, arity)) if arity <= 22 =>
        Select.unique(base.asTerm, s"_${idx + 1}").asExpr
      case Some((idx, _)) =>
        elemType match
          case '[e] =>
            '{ (${ base.asExprOf[Tuple] }).productElement(${ Expr(idx) }).asInstanceOf[e] }

  private def buildInputExpr(
      step: CompiledStep,
      seedVal: Expr[Any],
      slotsVal: Expr[Array[Any]]
  )(using Quotes): Expr[Any] =
    val resolvedExprs: List[Expr[Any]] = step.inputs.map {
      case InputRef.Seed(proj, elemType) =>
        projectExpr(seedVal, proj, elemType)
      case InputRef.ModuleOut(depIdx, providerOutType, proj, elemType) =>
        providerOutType match
          case '[depOutT] =>
            val baseOut: Expr[Any] = '{ $slotsVal(${ Expr(depIdx) }).asInstanceOf[depOutT] }
            projectExpr(baseOut, proj, elemType)
    }
    step.packKind match
      case PackKind.UnitVal       => '{ () }
      case PackKind.EmptyTupleVal => '{ EmptyTuple }
      case PackKind.SingleVal     => resolvedExprs.head
      case PackKind.TupleVal      => Expr.ofTupleFromSeq(resolvedExprs)

  private def emitFlatSteps(
      steps: List[CompiledStep],
      seedVal: Expr[Any],
      regVal: Expr[ConfigRegistry],
      slotsVal: Expr[Array[Any]],
      routeSlotsVal: Expr[Array[CommandsScope ?=> Unit]]
  )(using Quotes): Expr[List[Resource[IO, Unit]]] =
    val exprs: List[Expr[Resource[IO, Unit]]] = steps.map { step =>
      step.inType match
        case '[inT] =>
          step.outType match
            case '[outT] =>
              val typedMod = step.modExpr.asExprOf[GrootModule[inT, outT]]
              val idxExpr = Expr(step.idx)
              '{
                Resource.suspend(IO {
                  val inVal: inT = ${ buildInputExpr(step, seedVal, slotsVal).asExprOf[inT] }
                  $typedMod.service(inVal)(using $regVal).map { (outVal: outT) =>
                    $slotsVal($idxExpr) = outVal
                    $routeSlotsVal($idxExpr) = $typedMod.routes(outVal)
                  }
                })
              }
    }
    Expr.ofList(exprs)
