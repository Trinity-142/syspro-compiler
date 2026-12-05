import cats.data.State
import cats.syntax.all.*

object AstAnalyzer {
  private case class VarInfo(isMutable: Boolean, tpe: Type)
  private case class FuncSig(params: List[Type], returnType: Type)

  private case class AnalyzerState(
    symbolTable: Map[String, VarInfo] = Map.empty,
    functions: Map[String, FuncSig] = Map.empty,
    errors: List[String] = Nil,
    loopDepth: Int = 0,
    currentReturnType: Option[Type] = None
  )

  private type Analyzer[A] = State[AnalyzerState, A]

  private val noop: Analyzer[Unit] = State.pure(())

  private def inspect[A](f: AnalyzerState => A): Analyzer[A] = State.inspect(f)
  private def modify(f: AnalyzerState => AnalyzerState): Analyzer[Unit] = State.modify(f)

  // ------------ UTILITIES ------------

  private def addError(msg: String): Analyzer[Unit] =
    modify(s => s.copy(errors = msg :: s.errors))

  private def withScope[A](action: Analyzer[A]): Analyzer[A] = for {
    savedSymbols <- inspect(_.symbolTable)
    res          <- action
    _            <- modify(_.copy(symbolTable = savedSymbols))
  } yield res

  private def withLoop[A](action: Analyzer[A]): Analyzer[A] = for {
    _   <- modify(s => s.copy(loopDepth = s.loopDepth + 1))
    res <- action
    _   <- modify(s => s.copy(loopDepth = s.loopDepth - 1))
  } yield res

  private def withReturnType[A](returnType: Type)(action: Analyzer[A]): Analyzer[A] = for {
    saved <- inspect(_.currentReturnType)
    _     <- modify(_.copy(currentReturnType = Some(returnType)))
    res   <- action
    _     <- modify(_.copy(currentReturnType = saved))
  } yield res

  private def unify(a: Type, b: Type): Option[Type] = (a, b) match {
    case (Type.Error, _) | (_, Type.Error) => Some(Type.Error)
    case (Type.Void, _)  | (_, Type.Void)  => None
    case (Type.AnyInt, t) if t.isInt       => Some(t)
    case (t, Type.AnyInt) if t.isInt       => Some(t)
    case (x, y) if x == y                  => Some(x)
    case _                                 => None
  }

  private def checkType(expected: Type, actual: Type, coords: Coords, context: String): Analyzer[Unit] =
    if (unify(expected, actual).isDefined) noop
    else addError(s"Semantic error at ${coords.line}:${coords.column}: $context (expected $expected, got $actual)")

  private def registerFunc(ident: Token.Ident, signature: FuncSig): Analyzer[Unit] = for {
    exists <- inspect(_.functions.contains(ident.lexeme))
    _ <- if (exists)
      addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' is already defined")
    else
      modify(s => s.copy(functions = s.functions + (ident.lexeme -> signature)))
  } yield ()

  private def registerParams(params: List[Expr.Param]): Analyzer[Unit] =
    params.traverse_ { case Expr.Param(pIdent, tpe) =>
      for {
        exists <- inspect(_.symbolTable.contains(pIdent.lexeme))
        _ <- if (exists)
          addError(s"Semantic error at ${pIdent.line}:${pIdent.column}: parameter '${pIdent.lexeme}' is already defined")
        else
          modify(s => s.copy(symbolTable = s.symbolTable + (pIdent.lexeme -> VarInfo(true, tpe))))
      } yield ()
    }

  // ------------ ENTRY POINTS ------------

  def analyzeProgram(decls: List[TopDecl]): List[String] = {
    val hasMain = decls.exists {
      case TopDecl.FuncDecl(_, ident, _, _, _) => ident.lexeme == "main"
      case _                                   => false
    }

    val programAnalysis: Analyzer[Unit] = for {
      _ <- decls.traverse_ {
        case TopDecl.FuncDecl(_, ident, params, returnType, _) => registerFunc(ident, FuncSig(params.map(_.tpe), returnType))
        case TopDecl.ExternDecl(_, ident, params, returnType)  => registerFunc(ident, FuncSig(params.map(_.tpe), returnType))
        case TopDecl.ErrorDecl(_)                              => noop
      }
      _ <- if (hasMain) noop else addError("Semantic error: 'main' function must be explicitly defined")
      _ <- decls.traverse_(analyzeDecl)
    } yield ()

    programAnalysis.runS(AnalyzerState()).value.errors.reverse
  }

  def analyzeStmts(stmts: List[Stmt]): List[String] =
    stmts.traverse_(analyzeStmt).runS(AnalyzerState()).value.errors.reverse

  // ------------ TOP-LEVEL DECLARATIONS ------------

  private def analyzeDecl(decl: TopDecl): Analyzer[Unit] = decl match {
    case TopDecl.ExternDecl(_, _, params, _) =>
      withScope(registerParams(params))

    case TopDecl.FuncDecl(_, ident, params, returnType, body) =>
      withScope {
        withReturnType(returnType) {
          for {
            _ <- registerParams(params)
            _ <- analyzeStmt(body)
            _ <- if (returnType == Type.Void || returnType == Type.Error || hasReturnOnAllPaths(body)) noop
            else addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' must end with a 'return' statement on all paths")
          } yield ()
        }
      }

    case TopDecl.ErrorDecl(_) => noop
  }

  private def hasReturnOnAllPaths(stmt: Stmt): Boolean = stmt match {
    case _: Stmt.Return                              => true
    case Stmt.Block(_, stmts)                        => stmts.exists(hasReturnOnAllPaths)
    case Stmt.If(_, _, thenBranch, Some(elseBranch)) => hasReturnOnAllPaths(thenBranch) && hasReturnOnAllPaths(elseBranch)
    case _                                           => false
  }

  // ------------ STATEMENTS ------------

  private def analyzeStmt(stmt: Stmt): Analyzer[Unit] = stmt match {
    case Stmt.Decl(keyWord, ident, tpe, value) => for {
      valType <- analyzeExpr(value)
      _       <- checkType(tpe, valType, value, s"cannot initialize '${ident.lexeme}'")
      exists  <- inspect(_.symbolTable.contains(ident.lexeme))
      _ <- if (!exists) {
        val isMutable = keyWord.isInstanceOf[Token.Var]
        modify(s => s.copy(symbolTable = s.symbolTable + (ident.lexeme -> VarInfo(isMutable, tpe))))
      } else {
        addError(s"Semantic error at ${ident.line}:${ident.column}: '${ident.lexeme}' is already defined")
      }
    } yield ()

    case Stmt.Assign(ident, _, value) => for {
      varInfo <- inspect(_.symbolTable.get(ident.lexeme))
      _ <- varInfo match {
        case None =>
          addError(s"Semantic error at ${ident.line}:${ident.column}: '${ident.lexeme}' not found") *>
          analyzeExpr(value).void
        case Some(info) => for {
          _       <- if (info.isMutable) noop
          else addError(s"Semantic error at ${ident.line}:${ident.column}: reassignment to val '${ident.lexeme}'")
          valType <- analyzeExpr(value)
          _       <- checkType(info.tpe, valType, value, s"type mismatch in assignment to '${ident.lexeme}'")
        } yield ()
      }
    } yield ()

    case Stmt.If(_, cond, thenBranch, elseBranch) => for {
      condType <- analyzeExpr(cond)
      _        <- checkType(Type.Bool, condType, cond, "if condition must be Bool")
      _        <- withScope(analyzeStmt(thenBranch))
      _        <- elseBranch.traverse_(s => withScope(analyzeStmt(s)))
    } yield ()

    case Stmt.While(_, cond, body) => for {
      condType <- analyzeExpr(cond)
      _        <- checkType(Type.Bool, condType, cond, "while condition must be Bool")
      _        <- withLoop(withScope(analyzeStmt(body)))
    } yield ()

    case Stmt.Break(kw) =>
      inspect(_.loopDepth).flatMap { depth =>
        if (depth == 0) addError(s"Semantic error at ${kw.line}:${kw.column}: 'break' outside of loop")
        else noop
      }

    case Stmt.Continue(kw) =>
      inspect(_.loopDepth).flatMap { depth =>
        if (depth == 0) addError(s"Semantic error at ${kw.line}:${kw.column}: 'continue' outside of loop")
        else noop
      }

    case Stmt.Block(_, stmts) =>
      withScope(stmts.traverse_(analyzeStmt))

    case Stmt.Return(kw, exprOpt) => for {
      expected <- inspect(_.currentReturnType)
      actual   <- exprOpt.traverse(analyzeExpr)
      _ <- (expected, actual) match {
        case (Some(Type.Void), Some(_)) =>
          addError(s"Semantic error at ${kw.line}:${kw.column}: Void function cannot return a value")
        case (Some(ret), None) if ret != Type.Void && ret != Type.Error =>
          addError(s"Semantic error at ${kw.line}:${kw.column}: function must return a value of type $ret")
        case (Some(ret), Some(t)) if ret != Type.Void =>
          checkType(ret, t, kw, "return type mismatch")
        case _ => noop
      }
    } yield ()

    case Stmt.ExprStmt(expr) => analyzeExpr(expr).void
    case Stmt.ErrorStmt(_)   => noop
  }

  // ------------ EXPRESSIONS ------------

  private def analyzeExpr(expr: Expr): Analyzer[Type] = expr match {
    case Expr.Ident(ident) =>
      inspect(_.symbolTable.get(ident.lexeme)).flatMap {
        case None       => addError(s"Semantic error at ${ident.line}:${ident.column}: '${ident.lexeme}' not found").as(Type.Error)
        case Some(info) => State.pure(info.tpe)
      }

    case Expr.Call(ident, args) =>
      inspect(_.functions.get(ident.lexeme)).flatMap {
        case None =>
          addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' not found") *>
          args.traverse_(analyzeExpr).as(Type.Error)
        case Some(info) => for {
          argTypes <- args.traverse(analyzeExpr)
          _ <- if (info.params.length != args.length)
            addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' expects ${info.params.length} arguments, but ${args.length} given")
          else
            info.params.zip(args.zip(argTypes)).traverse_ { case (paramTpe, (argExpr, argTpe)) =>
              checkType(paramTpe, argTpe, argExpr, s"argument type mismatch in call to '${ident.lexeme}'")
            }
        } yield info.returnType
      }

    case Expr.Binary(left, op, right) => for {
      lt <- analyzeExpr(left)
      rt <- analyzeExpr(right)
      res <- if (lt == Type.Error || rt == Type.Error) {
        State.pure(Type.Error)
      } else op match {
        case _: (Token.Plus | Token.Minus | Token.Mult | Token.Div) =>
          unify(lt, rt).filter(_.isInt) match {
            case Some(t) => State.pure(t)
            case None    => addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires matching integer operands, got $lt and $rt").as(Type.AnyInt)
          }

        case _: (Token.Lt | Token.Gt | Token.Le | Token.Ge) =>
          unify(lt, rt).filter(_.isInt) match {
            case Some(_) => State.pure(Type.Bool)
            case None    => addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires matching integer operands, got $lt and $rt").as(Type.Bool)
          }

        case _: (Token.Eq | Token.Ne) =>
          unify(lt, rt) match {
            case Some(_) => State.pure(Type.Bool)
            case None    => addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires matching operands, got $lt and $rt").as(Type.Bool)
          }

        case _: (Token.And | Token.Or) =>
          if (lt == Type.Bool && rt == Type.Bool) State.pure(Type.Bool)
          else addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires Bool operands, got $lt and $rt").as(Type.Bool)

        case _ => State.pure(Type.Error)
      }
    } yield res

    case Expr.Unary(op, inner) => for {
      t <- analyzeExpr(inner)
      res <- if (t == Type.Error) {
        State.pure(Type.Error)
      } else op match {
        case _: Token.Not =>
          if (t == Type.Bool) State.pure(Type.Bool)
          else addError(s"Semantic error at ${op.line}:${op.column}: operator '!' requires Bool operand, got $t").as(Type.Bool)

        case _: Token.Minus =>
          if (t.isInt) State.pure(t)
          else addError(s"Semantic error at ${op.line}:${op.column}: unary '-' requires integer operand, got $t").as(Type.AnyInt)

        case _ => State.pure(Type.Error)
      }
    } yield res

    case Expr.Cast(kw, targetType, inner) => for {
      src <- analyzeExpr(inner)
      res <- if (src == Type.Error || targetType == Type.Error) {
        State.pure(targetType)
      } else {
        val valid =
          (src.isInt && targetType.isInt) ||
          (src == Type.Bool && targetType.isInt) ||
          (src.isInt && targetType == Type.Bool)
        if (valid) State.pure(targetType)
        else addError(s"Semantic error at ${kw.line}:${kw.column}: cannot cast from $src to $targetType").as(targetType)
      }
    } yield res

    case _: Expr.IntLiteral               => State.pure(Type.AnyInt)
    case _: Expr.StringLiteral            => State.pure(Type.String)
    case _: Expr.BoolLiteral              => State.pure(Type.Bool)
    case _: (Expr.Param | Expr.ErrorExpr) => State.pure(Type.Error)
  }
}
