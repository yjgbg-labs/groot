package groot

import java.nio.file.{Files, InvalidPathException, Path}
import scala.jdk.CollectionConverters.*
import scala.quoted.*

object ModuleMacros:
  /** Discover all top-level module `object`s extending `M` under `groot` (excluding `groot.core`) at compile time. */
  inline def discover[M]: Vector[M] = ${ discoverImpl[M] }

  private def discoverImpl[M: Type](using Quotes): Expr[Vector[M]] =
    import quotes.reflect.*

    val targetTpe = TypeRepr.of[M]
    val rootPkgName = "groot"
    val corePrefix = "groot.core"
    def isCorePkg(name: String): Boolean = name == corePrefix || name.startsWith(s"$corePrefix.")

    val pkgNames = scala.collection.mutable.LinkedHashSet[String](rootPkgName)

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

    val discovered = scala.collection.mutable.Map.empty[String, Expr[M]]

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
              discovered.getOrElseUpdate(sym.fullName, ref.asExprOf[M])
        }
    }

    val sortedExprs = discovered.toVector.sortBy(_._1).map(_._2)
    if sortedExprs.isEmpty then
      report.errorAndAbort(s"No module objects extending ${targetTpe.show} discovered under package '$rootPkgName'")
    val listExpr = Expr.ofList(sortedExprs.toList)
    '{ $listExpr.toVector }
