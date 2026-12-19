import TypedLValue.Var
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

  private def resolveAnyInt(expr: TypedExpr, target: Type): TypedExpr = {
    val concrete = if (target.isInt && target != Type.AnyInt) target else Type.Int64
    def loop(e: TypedExpr): TypedExpr = e match {
      case TypedExpr.IntLiteral(v, Type.AnyInt)    => TypedExpr.IntLiteral(v, concrete)
      case TypedExpr.Unary(op, inner, Type.AnyInt) => TypedExpr.Unary(op, loop(inner), concrete)
      case TypedExpr.Binary(l, op, r, Type.AnyInt) => TypedExpr.Binary(loop(l), op, loop(r), concrete)
      case other                                   => other
    }
    loop(expr)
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

  private def registerParams(params: List[Param]): Analyzer[Unit] =
    params.traverse_ { case Param(pIdent, tpe) =>
      for {
        exists <- inspect(_.symbolTable.contains(pIdent.lexeme))
        _ <- if (exists)
          addError(s"Semantic error at ${pIdent.line}:${pIdent.column}: parameter '${pIdent.lexeme}' is already defined")
        else
          modify(s => s.copy(symbolTable = s.symbolTable + (pIdent.lexeme -> VarInfo(true, tpe))))
      } yield ()
    }

  // ------------ ENTRY POINTS ------------

  def analyzeProgram(decls: List[TopDecl]): Either[List[String], List[TypedTopDecl]] = {
    val validDecls: List[TopDecl.FuncDecl | TopDecl.ExternDecl] = decls.collect {
      case d: TopDecl.FuncDecl => d
      case d: TopDecl.ExternDecl => d
    }

    val hasMain = validDecls.exists {
      case TopDecl.FuncDecl(_, ident, _, _, _) => ident.lexeme == "main"
      case _                                   => false
    }

    val programAnalysis: Analyzer[List[TypedTopDecl]] = for {
      _ <- validDecls.traverse_ {
        case TopDecl.FuncDecl(_, ident, params, returnType, _) => registerFunc(ident, FuncSig(params.map(_.tpe), returnType))
        case TopDecl.ExternDecl(_, ident, params, returnType)  => registerFunc(ident, FuncSig(params.map(_.tpe), returnType))
      }
      _          <- if (hasMain) noop else addError("Semantic error: 'main' function must be explicitly defined")
      typedDecls <- validDecls.traverse(analyzeDecl)
    } yield typedDecls

    val (finalState, typedDecls) = programAnalysis.run(AnalyzerState()).value
    Either.cond(finalState.errors.isEmpty, typedDecls, finalState.errors.reverse)
  }

  def analyzeStmts(stmts: List[Stmt]): Either[List[String], List[TypedStmt]] = {
    val (finalState, typedStmts) = stmts.traverse(analyzeStmt).run(AnalyzerState()).value
    Either.cond(finalState.errors.isEmpty, typedStmts, finalState.errors.reverse)
  }

  // ------------ TOP-LEVEL DECLARATIONS ------------

  private def analyzeDecl(decl: TopDecl.FuncDecl | TopDecl.ExternDecl): Analyzer[TypedTopDecl] = decl match {
    case TopDecl.ExternDecl(_, ident, params, returnType) =>
      withScope(registerParams(params)).as(TypedTopDecl.ExternDecl(ident.lexeme, params.map(_.tpe), returnType))

    case TopDecl.FuncDecl(_, ident, params, returnType, body) =>
      withScope {
        withReturnType(returnType) {
          for {
            _         <- registerParams(params)
            typedBody <- body.stmts.traverse(analyzeStmt)
            _         <- if (returnType == Type.Void || returnType == Type.Error || hasReturnOnAllPaths(body)) noop
            else addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' must end with a 'return' statement on all paths")
          } yield TypedTopDecl.FuncDecl(ident.lexeme, params.map(p => (p.ident.lexeme, p.tpe)), returnType, typedBody)
        }
      }
  }

  private def hasReturnOnAllPaths(stmt: Stmt): Boolean = stmt match {
    case _: Stmt.Return                              => true
    case Stmt.Block(_, stmts)                        => stmts.exists(hasReturnOnAllPaths)
    case Stmt.If(_, _, thenBranch, Some(elseBranch)) => hasReturnOnAllPaths(thenBranch) && hasReturnOnAllPaths(elseBranch)
    case _                                           => false
  }

  // ------------ STATEMENTS ------------

  private def analyzeStmt(stmt: Stmt): Analyzer[TypedStmt] = stmt match {
    case Stmt.Decl(keyWord, ident, tpe, Some(value)) => for {
      typedVal <- analyzeExpr(value)
      _        <- checkType(tpe, typedVal.tpe, value, s"type mismatch in declaration of '${ident.lexeme}'")
      exists   <- inspect(_.symbolTable.contains(ident.lexeme))
      _ <- if (!exists) {
        val isMutable = keyWord.isInstanceOf[Token.Var]
        modify(s => s.copy(symbolTable = s.symbolTable + (ident.lexeme -> VarInfo(isMutable, tpe))))
      } else {
        addError(s"Semantic error at ${ident.line}:${ident.column}: '${ident.lexeme}' is already defined")
      }
    } yield TypedStmt.Decl(ident.lexeme, tpe, Some(resolveAnyInt(typedVal, tpe)))
    case Stmt.Decl(_, _, _, None) => ???

    case Stmt.Assign(Expr.Ident(ident), _, value) => for {
      varInfo  <- inspect(_.symbolTable.get(ident.lexeme))
      typedVal <- analyzeExpr(value)
      res      <- varInfo match {
        case None =>
          addError(s"Semantic error at ${ident.line}:${ident.column}: '${ident.lexeme}' not found")
          .as(TypedStmt.Assign(TypedLValue.Var(ident.lexeme, Type.Error), typedVal))
        case Some(info) => for {
          _ <- if (info.isMutable) noop
          else addError(s"Semantic error at ${ident.line}:${ident.column}: reassignment to val '${ident.lexeme}'")
          _ <- checkType(info.tpe, typedVal.tpe, value, s"type mismatch in assignment to '${ident.lexeme}'")
        } yield TypedStmt.Assign(TypedLValue.Var(ident.lexeme, info.tpe), resolveAnyInt(typedVal, info.tpe))
      }
    } yield res
    case Stmt.Assign(_, _, _) => ???

    case Stmt.If(_, cond, thenBranch, elseBranch) => for {
      typedCond <- analyzeExpr(cond)
      _         <- checkType(Type.Bool, typedCond.tpe, cond, "if condition must be Bool")
      typedThen <- withScope(analyzeStmt(thenBranch))
      typedElse <- elseBranch.traverse(s => withScope(analyzeStmt(s)))
    } yield TypedStmt.If(typedCond, typedThen, typedElse)

    case Stmt.While(_, cond, body) => for {
      typedCond <- analyzeExpr(cond)
      _         <- checkType(Type.Bool, typedCond.tpe, cond, "while condition must be Bool")
      typedBody <- withLoop(withScope(analyzeStmt(body)))
    } yield TypedStmt.While(typedCond, typedBody)

    case Stmt.Break(kw) =>
      inspect(_.loopDepth).flatMap { depth =>
        if (depth == 0) addError(s"Semantic error at ${kw.line}:${kw.column}: 'break' outside of loop")
        else noop
      }.as(TypedStmt.Break)

    case Stmt.Continue(kw) =>
      inspect(_.loopDepth).flatMap { depth =>
        if (depth == 0) addError(s"Semantic error at ${kw.line}:${kw.column}: 'continue' outside of loop")
        else noop
      }.as(TypedStmt.Continue)

    case Stmt.Block(_, stmts) =>
      withScope(stmts.traverse(analyzeStmt)).map(TypedStmt.Block(_))

    case Stmt.Return(kw, exprOpt) => for {
      expected <- inspect(_.currentReturnType)
      actual   <- exprOpt.traverse(analyzeExpr)
      _ <- (expected, actual) match {
        case (Some(Type.Void), Some(_)) =>
          addError(s"Semantic error at ${kw.line}:${kw.column}: Void function cannot return a value")
        case (Some(ret), None) if ret != Type.Void && ret != Type.Error =>
          addError(s"Semantic error at ${kw.line}:${kw.column}: function must return a value of type $ret")
        case (Some(ret), Some(e)) if ret != Type.Void =>
          checkType(ret, e.tpe, kw, "return type mismatch")
        case _ => noop
      }
      targetType = expected.getOrElse(Type.Int64)
    } yield TypedStmt.Return(actual.map(e => resolveAnyInt(e, targetType)))

    case Stmt.ExprStmt(expr) =>
      analyzeExpr(expr).map(e => TypedStmt.ExprStmt(resolveAnyInt(e, Type.Int64)))

    case Stmt.ErrorStmt(_) =>
      State.pure(TypedStmt.Block(Nil))
  }

  // ------------ EXPRESSIONS ------------

  private def analyzeExpr(expr: Expr): Analyzer[TypedExpr] = expr match {
    case Expr.Ident(ident) =>
      inspect(_.symbolTable.get(ident.lexeme)).flatMap {
        case None =>
          addError(s"Semantic error at ${ident.line}:${ident.column}: '${ident.lexeme}' not found")
          .as(TypedExpr.Ident(ident.lexeme, Type.Error))
        case Some(info) =>
          State.pure(TypedExpr.Ident(ident.lexeme, info.tpe))
      }

    case Expr.Call(ident, args) =>
      inspect(_.functions.get(ident.lexeme)).flatMap {
        case None => for {
          _         <- addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' not found")
          typedArgs <- args.traverse(analyzeExpr)
        } yield TypedExpr.Call(ident.lexeme, typedArgs, Type.Error)

        case Some(info) => for {
          typedArgs    <- args.traverse(analyzeExpr)
          resolvedArgs <-
            if (info.params.length != args.length)
              addError(s"Semantic error at ${ident.line}:${ident.column}: function '${ident.lexeme}' expects ${info.params.length} arguments, but ${args.length} given")
              .as(typedArgs)
            else
              info.params.zip(args.zip(typedArgs)).traverse { case (paramTpe, (argExpr, typedArg)) =>
                checkType(paramTpe, typedArg.tpe, argExpr, s"argument type mismatch in call to '${ident.lexeme}'")
                .as(resolveAnyInt(typedArg, paramTpe))
            }
        } yield TypedExpr.Call(ident.lexeme, resolvedArgs, info.returnType)
      }

    case Expr.Binary(left, op, right) => for {
      l <- analyzeExpr(left)
      r <- analyzeExpr(right)
      hasErr = l.tpe == Type.Error || r.tpe == Type.Error
      res <- op match {
        case _: (Token.Plus | Token.Minus | Token.Mult | Token.Div | Token.Mod) =>
          if (hasErr) State.pure(TypedExpr.Binary(l, op, r, Type.Error))
          else unify(l.tpe, r.tpe).filter(_.isInt) match {
            case Some(t) =>
              val (rl, rr) = if (t == Type.AnyInt) (l, r) else (resolveAnyInt(l, t), resolveAnyInt(r, t))
              State.pure(TypedExpr.Binary(rl, op, rr, t))
            case None =>
              addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires matching integer operands, got ${l.tpe} and ${r.tpe}")
              .as(TypedExpr.Binary(l, op, r, Type.AnyInt))
          }

        case _: (Token.Lt | Token.Gt | Token.Le | Token.Ge) =>
          if (hasErr) State.pure(TypedExpr.Binary(l, op, r, Type.Bool))
          else unify(l.tpe, r.tpe).filter(_.isInt) match {
            case Some(t) =>
              val target = if (t == Type.AnyInt) Type.Int64 else t
              State.pure(TypedExpr.Binary(resolveAnyInt(l, target), op, resolveAnyInt(r, target), Type.Bool))
            case None =>
              addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires matching integer operands, got ${l.tpe} and ${r.tpe}")
              .as(TypedExpr.Binary(l, op, r, Type.Bool))
          }

        case _: (Token.Eq | Token.Ne) =>
          if (hasErr) State.pure(TypedExpr.Binary(l, op, r, Type.Bool))
          else unify(l.tpe, r.tpe) match {
            case Some(t) =>
              val target = if (t == Type.AnyInt) Type.Int64 else t
              State.pure(TypedExpr.Binary(resolveAnyInt(l, target), op, resolveAnyInt(r, target), Type.Bool))
            case None =>
              addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires matching operands, got ${l.tpe} and ${r.tpe}")
              .as(TypedExpr.Binary(l, op, r, Type.Bool))
          }

        case _: (Token.And | Token.Or) =>
          if (hasErr || (l.tpe == Type.Bool && r.tpe == Type.Bool))
            State.pure(TypedExpr.Binary(l, op, r, Type.Bool))
          else
            addError(s"Semantic error at ${op.line}:${op.column}: operator '${op.lexeme}' requires Bool operands, got ${l.tpe} and ${r.tpe}")
            .as(TypedExpr.Binary(l, op, r, Type.Bool))

        case _ => State.pure(TypedExpr.Binary(l, op, r, Type.Error))
      }
    } yield res

    case Expr.Unary(op, inner) => for {
      tInner <- analyzeExpr(inner)
      res <- op match {
        case _: Token.Not =>
          if (tInner.tpe == Type.Error || tInner.tpe == Type.Bool)
            State.pure(TypedExpr.Unary(op, tInner, Type.Bool))
          else
            addError(s"Semantic error at ${op.line}:${op.column}: operator '!' requires Bool operand, got ${tInner.tpe}")
            .as(TypedExpr.Unary(op, tInner, Type.Bool))

        case _: Token.Minus =>
          if (tInner.tpe == Type.Error)
            State.pure(TypedExpr.Unary(op, tInner, Type.Error))
          else if (tInner.tpe.isInt)
            State.pure(TypedExpr.Unary(op, tInner, tInner.tpe))
          else
            addError(s"Semantic error at ${op.line}:${op.column}: unary '-' requires integer operand, got ${tInner.tpe}")
            .as(TypedExpr.Unary(op, tInner, Type.AnyInt))

        case _ => State.pure(TypedExpr.Unary(op, tInner, Type.Error))
      }
    } yield res

    case Expr.Cast(kw, targetType, inner) => for {
      tInner <- analyzeExpr(inner)
      resolvedInner = resolveAnyInt(tInner, Type.Int64)
      res <- if (tInner.tpe == Type.Error || targetType == Type.Error) {
        State.pure(TypedExpr.Cast(targetType, resolvedInner))
      } else {
        val valid =
          (tInner.tpe.isInt && targetType.isInt) ||
          (tInner.tpe == Type.Bool && targetType.isInt) ||
          (tInner.tpe.isInt && targetType == Type.Bool)
        if (valid) State.pure(TypedExpr.Cast(targetType, resolvedInner))
        else addError(s"Semantic error at ${kw.line}:${kw.column}: cannot cast from ${tInner.tpe} to $targetType")
        .as(TypedExpr.Cast(targetType, resolvedInner))
      }
    } yield res

    case Expr.IntLiteral(value, _)        => State.pure(TypedExpr.IntLiteral(value, Type.AnyInt))
    case Expr.StringLiteral(value, _)     => State.pure(TypedExpr.StringLiteral(value))
    case Expr.BoolLiteral(value, _)       => State.pure(TypedExpr.BoolLiteral(value))
    case _: Expr.ErrorExpr => State.pure(TypedExpr.IntLiteral(0, Type.Error))
  }
}
