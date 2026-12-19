import cats.data.{Chain, State}
import cats.syntax.all.*

import java.nio.charset.StandardCharsets
import scala.util.Try

object IRGenerator {
  private case class CodegenState(
    nextRegId: Int = 1,
    nextLabelId: Int = 1,
    currentLabel: String = "entry",
    identToMem: Map[String, String] = Map.empty,
    loopStack: List[(String, String)] = List.empty,
    instructions: Chain[String] = Chain.empty,
    strings: Map[String, String] = Map.empty,
    stringDecls: Chain[String] = Chain.empty,
    needsStrcmp: Boolean = false
  )

  private type Codegen[A] = State[CodegenState, A]

  private val noop: Codegen[Unit] = State.pure(())

  private def pure[A](value: A): Codegen[A] = State.pure(value)

  private def inspect[A](f: CodegenState => A): Codegen[A] = State.inspect(f)
  
  private def modify(f: CodegenState => CodegenState): Codegen[Unit] = State.modify(f)

  // ------------ UTILITIES ------------

  private def llvmType(t: Type): String = t match {
    case Type.Int8 => "i8"
    case Type.Int16 => "i16"
    case Type.Int32 => "i32"
    case Type.Int64 => "i64"
    case Type.Bool => "i1"
    case Type.String => "ptr"
    case Type.Void => "void"
    case _ => ???
  }

  private def llvmAlign(t: Type): Int = t match {
    case Type.Int8 | Type.Bool => 1
    case Type.Int16 => 2
    case Type.Int32 => 4
    case Type.Int64 | Type.String => 8
    case _ => ???
  }

  private def bitWidth(t: Type): Int = t match {
    case Type.Int8 => 8
    case Type.Int16 => 16
    case Type.Int32 => 32
    case Type.Int64 => 64
    case _ => ???
  }

  private def truncInt(v: Long, t: Type): Long = t match {
    case Type.Int8 => v.toByte.toLong
    case Type.Int16 => v.toShort.toLong
    case Type.Int32 => v.toInt.toLong
    case _ => v
  }

  private def reset: Codegen[Unit] =
    modify(_.copy(
      nextRegId = 1,
      nextLabelId = 1,
      currentLabel = "entry",
      identToMem = Map.empty,
      loopStack = Nil,
      instructions = Chain.empty
    ))

  private def emitInstr(instr: String): Codegen[Unit] =
    modify(s => s.copy(instructions = s.instructions.append(instr)))

  private def emitLabel(label: String): Codegen[Unit] =
    modify(s => s.copy(
      instructions = s.instructions.append(s"$label:"),
      currentLabel = label
    ))

  private def getNextReg(prefix: String = ""): Codegen[String] = State { s =>
    val name = if (prefix.nonEmpty) s"%$prefix.${s.nextRegId}" else s"%${s.nextRegId}"
    (s.copy(nextRegId = s.nextRegId + 1), name)
  }

  private def getNextLabel(prefix: String): Codegen[String] = State { s =>
    (s.copy(nextLabelId = s.nextLabelId + 1), s"$prefix.${s.nextLabelId}")
  }

  private val getCurrentLabel: Codegen[String] = inspect(_.currentLabel)

  private def withScope[A](action: Codegen[A]): Codegen[A] = for {
    saved <- inspect(_.identToMem)
    res   <- action
    _     <- modify(_.copy(identToMem = saved))
  } yield res

  private def withLoop[A](condLabel: String, endLabel: String)(action: Codegen[A]): Codegen[A] = for {
    _   <- modify(s => s.copy(loopStack = (condLabel, endLabel) :: s.loopStack))
    res <- action
    _   <- modify(s => s.copy(loopStack = s.loopStack.tail))
  } yield res

  private def emitBrAndLabel(targetLabel: String, nextLabel: String): Codegen[Unit] = for {
    lastLine <- inspect(_.instructions.lastOption.map(_.trim).getOrElse(""))
    _ <- if (lastLine.startsWith("ret ") || lastLine.startsWith("br ")) {
      emitLabel(nextLabel)
    } else {
      emitInstr(s"  br label %$targetLabel") *> emitLabel(nextLabel)
    }
  } yield ()

  private def getIdentPtr(name: String): Codegen[String] =
    inspect(_.identToMem(name))

  private def addIdentPtr(name: String, ptrReg: String): Codegen[Unit] =
    modify(s => s.copy(identToMem = s.identToMem + (name -> ptrReg)))

  // ------------ ENTRY POINTS ------------

  def codeGenProgram(decls: List[TypedTopDecl]): String = {
    val header =
      """|; ModuleID = 'spl'
         |source_filename = "spl"
         |target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"
         |target triple = "x86_64-unknown-linux-gnu"""".stripMargin

    val hasStrcmp = decls.exists {
      case TypedTopDecl.ExternDecl(name, _, _) => name == "strcmp"
      case TypedTopDecl.FuncDecl(name, _, _, _) => name == "strcmp"
    }

    val (finalState, declsIR) = decls.traverse(codeGenDecl).run(CodegenState()).value

    val runtimeDecls =
      if (finalState.needsStrcmp && !hasStrcmp) List("declare i32 @strcmp(ptr, ptr)")
      else Nil

    val sections = List(
      header,
      finalState.stringDecls.toList.mkString("\n"),
      runtimeDecls.mkString("\n"),
      declsIR.map(_.mkString("\n")).mkString("\n\n")
    ).filter(_.nonEmpty)

    sections.mkString("\n\n") + "\n"
  }

  // ------------ TOP-LEVEL DECLARATIONS ------------

  private def codeGenDecl(decl: TypedTopDecl): Codegen[List[String]] = decl match {
    case TypedTopDecl.ExternDecl(name, params, returnType) =>
      val paramTypes = params.map(llvmType).mkString(", ")
      pure(List(s"declare ${llvmType(returnType)} @$name($paramTypes)"))

    case TypedTopDecl.FuncDecl(name, params, returnType, body) =>
      val paramSig = params.map { case (pName, pType) => s"${llvmType(pType)} %$pName" }.mkString(", ")

      for {
        _ <- reset
        _ <- params.traverse_ { case (pName, pType) =>
          val irTy = llvmType(pType)
          val align = llvmAlign(pType)
          for {
            ptrReg <- getNextReg(pName)
            _ <- emitInstr(s"  $ptrReg = alloca $irTy, align $align")
            _ <- emitInstr(s"  store $irTy %$pName, ptr $ptrReg, align $align")
            _ <- addIdentPtr(pName, ptrReg)
          } yield ()
        }
        _ <- body.traverse_(genStmt)
        lastLine <- inspect(_.instructions.lastOption.map(_.trim).getOrElse(""))
        _ <- if (!lastLine.startsWith("ret ") && !lastLine.startsWith("br ")) {
          if (returnType == Type.Void) emitInstr("  ret void")
          else emitInstr("  unreachable")
        } else noop
        _ <- emitInstr("}")
        bodyInstrs <- inspect(_.instructions.toList)
      } yield s"define ${llvmType(returnType)} @$name($paramSig) {" :: "entry:" :: bodyInstrs
  }

  // ------------ EXPRESSIONS ------------

  private def genExpr(expr: TypedExpr): Codegen[String] = expr match {
    case TypedExpr.Binary(left, _: Token.And, right, _) => for {
      lhsCond     <- genExpr(left)
      lhsLabelEnd <- getCurrentLabel
      rhsLabel    <- getNextLabel("and.rhs")
      endLabel    <- getNextLabel("and.end")
      _           <- emitInstr(s"  br i1 $lhsCond, label %$rhsLabel, label %$endLabel")
      _           <- emitLabel(rhsLabel)

      rhsCond     <- genExpr(right)
      rhsLabelEnd <- getCurrentLabel
      resReg      <- getNextReg("andtmp")
      _           <- emitInstr(s"  br label %$endLabel")
      _           <- emitLabel(endLabel)
      _           <- emitInstr(s"  $resReg = phi i1 [ false, %$lhsLabelEnd ], [ $rhsCond, %$rhsLabelEnd ]")
    } yield resReg

    case TypedExpr.Binary(left, _: Token.Or, right, _) => for {
      lhsCond     <- genExpr(left)
      lhsLabelEnd <- getCurrentLabel
      rhsLabel    <- getNextLabel("or.rhs")
      endLabel    <- getNextLabel("or.end")
      _           <- emitInstr(s"  br i1 $lhsCond, label %$endLabel, label %$rhsLabel")
      _           <- emitLabel(rhsLabel)

      rhsCond     <- genExpr(right)
      rhsLabelEnd <- getCurrentLabel
      resReg      <- getNextReg("ortmp")
      _           <- emitInstr(s"  br label %$endLabel")
      _           <- emitLabel(endLabel)
      _           <- emitInstr(s"  $resReg = phi i1 [ true, %$lhsLabelEnd ], [ $rhsCond, %$rhsLabelEnd ]")
    } yield resReg

    case TypedExpr.Binary(left, op, right, _) => for {
      lhs <- genExpr(left)
      rhs <- genExpr(right)
      res <- tryFoldConstants(lhs, op, rhs, left.tpe) match {
        case Some(folded) => pure(folded)
        case None => op match {
          case _: (Token.Plus | Token.Minus | Token.Mult | Token.Div | Token.Mod) =>
            val irOp = op match {
              case _: Token.Plus  => "add"
              case _: Token.Minus => "sub"
              case _: Token.Div   => "sdiv"
              case _: Token.Mult  => "mul"
              case _: Token.Mod   => "srem"
              case _              => ???
            }
            for {
              resReg <- getNextReg(irOp)
              _      <- emitInstr(s"  $resReg = $irOp ${llvmType(left.tpe)} $lhs, $rhs")
            } yield resReg

          case _: (Token.Eq | Token.Ne) if left.tpe == Type.String =>
            val cmpPred = if (op.isInstanceOf[Token.Eq]) "eq" else "ne"
            for {
              _      <- modify(_.copy(needsStrcmp = true))
              cmpReg <- getNextReg("strcmp")
              resReg <- getNextReg(s"str$cmpPred")
              _      <- emitInstr(s"  $cmpReg = call i32 @strcmp(ptr $lhs, ptr $rhs)")
              _      <- emitInstr(s"  $resReg = icmp $cmpPred i32 $cmpReg, 0")
            } yield resReg

          case _: (Token.Eq | Token.Ne | Token.Lt | Token.Gt | Token.Le | Token.Ge) =>
            val cmpPred = op match {
              case _: Token.Eq => "eq"
              case _: Token.Ne => "ne"
              case _: Token.Lt => "slt"
              case _: Token.Gt => "sgt"
              case _: Token.Le => "sle"
              case _: Token.Ge => "sge"
              case _           => ???
            }
            for {
              resReg <- getNextReg(s"${cmpPred}tmp")
              _      <- emitInstr(s"  $resReg = icmp $cmpPred ${llvmType(left.tpe)} $lhs, $rhs")
            } yield resReg

          case _ => ???
        }
      }
    } yield res

    case TypedExpr.IntLiteral(value, tpe) =>
      pure(truncInt(value, tpe).toString)

    case TypedExpr.BoolLiteral(value) =>
      pure(if (value) "true" else "false")

    case TypedExpr.StringLiteral(value) => State { s =>
      s.strings.get(value) match {
        case Some(globalName) => (s, globalName)
        case None =>
          val globalName = s"@.str.${s.strings.size}"
          val bytes = value.getBytes(StandardCharsets.UTF_8)
          val escaped = bytes.map { b =>
            if (b >= 0x20 && b <= 0x7e && b != '"' && b != '\\') b.toChar.toString
            else f"\\$b%02X"
          }.mkString
          val decl = s"""$globalName = private constant [${bytes.length + 1} x i8] c"$escaped\\00""""
          val next = s.copy(
            strings = s.strings + (value -> globalName),
            stringDecls = s.stringDecls.append(decl)
          )
          (next, globalName)
      }
    }

    case TypedExpr.Ident(name, tpe) => for {
      ptrReg <- getIdentPtr(name)
      resReg <- getNextReg(name)
      _      <- emitInstr(s"  $resReg = load ${llvmType(tpe)}, ptr $ptrReg, align ${llvmAlign(tpe)}")
    } yield resReg

    case TypedExpr.Call(name, args, returnType) => for {
      argRegs <- args.traverse(genExpr)
      argsStr  = args.zip(argRegs).map { case (a, r) => s"${llvmType(a.tpe)} $r" }.mkString(", ")
      res     <- if (returnType == Type.Void) {
        emitInstr(s"  call void @$name($argsStr)").as("")
      } else {
        for {
          resReg <- getNextReg(s"call.$name")
          _      <- emitInstr(s"  $resReg = call ${llvmType(returnType)} @$name($argsStr)")
        } yield resReg
      }
    } yield res

    case TypedExpr.Unary(op, inner, tpe) => for {
      rhs <- genExpr(inner)
      res <- op match {
        case _: Token.Minus => rhs.toLongOption match {
          case Some(value) => pure(truncInt(-value, tpe).toString)
          case None => for {
            resReg <- getNextReg("unaryMinus")
            _      <- emitInstr(s"  $resReg = sub ${llvmType(tpe)} 0, $rhs")
          } yield resReg
        }

        case _: Token.Not => rhs match {
          case "true"  => pure("false")
          case "false" => pure("true")
          case _ => for {
            resReg <- getNextReg("not")
            _      <- emitInstr(s"  $resReg = xor i1 $rhs, true")
          } yield resReg
        }

        case _ => ???
      }
    } yield res

    case TypedExpr.Cast(targetType, src) => for {
      srcVal <- genExpr(src)
      res    <- if (src.tpe == targetType) {
        pure(srcVal)
      } else if (src.tpe.isInt && targetType.isInt) {
        val castOp = if (bitWidth(src.tpe) < bitWidth(targetType)) "sext" else "trunc"
        for {
          resReg <- getNextReg(castOp)
          _      <- emitInstr(s"  $resReg = $castOp ${llvmType(src.tpe)} $srcVal to ${llvmType(targetType)}")
        } yield resReg
      } else if (src.tpe == Type.Bool && targetType.isInt) {
        for {
          resReg <- getNextReg("b2i")
          _      <- emitInstr(s"  $resReg = zext i1 $srcVal to ${llvmType(targetType)}")
        } yield resReg
      } else if (src.tpe.isInt && targetType == Type.Bool) {
        for {
          resReg <- getNextReg("i2b")
          _      <- emitInstr(s"  $resReg = icmp ne ${llvmType(src.tpe)} $srcVal, 0")
        } yield resReg
      } else ???
    } yield res
  }

  // ------------ STATEMENTS ------------

  private def genStmt(stmt: TypedStmt): Codegen[Unit] = stmt match {
    case TypedStmt.Decl(name, tpe, Some(value)) =>
      val irTy = llvmType(tpe)
      val align = llvmAlign(tpe)
      for {
        valReg <- genExpr(value)
        ptrReg <- getNextReg(name)
        _ <- emitInstr(s"  $ptrReg = alloca $irTy, align $align")
        _ <- emitInstr(s"  store $irTy $valReg, ptr $ptrReg, align $align")
        _ <- addIdentPtr(name, ptrReg)
      } yield ()
    case TypedStmt.Decl(_, _, None) => ???

    case TypedStmt.Assign(TypedLValue.Var(name, tpe), value) => for {
      valReg <- genExpr(value)
      ptrReg <- getIdentPtr(name)
      _ <- emitInstr(s"  store ${llvmType(tpe)} $valReg, ptr $ptrReg, align ${llvmAlign(tpe)}")
    } yield ()
    case TypedStmt.Assign(_, _) => ???

    case TypedStmt.Return(Some(expr)) => for {
      valReg <- genExpr(expr)
      _ <- emitInstr(s"  ret ${llvmType(expr.tpe)} $valReg")
    } yield ()

    case TypedStmt.Return(None) =>
      emitInstr("  ret void")

    case TypedStmt.ExprStmt(expr) =>
      genExpr(expr).void

    case TypedStmt.Block(stmts) =>
      withScope(stmts.traverse_(genStmt))

    case TypedStmt.If(cond, thenBranch, elseBranch) => for {
      condReg   <- genExpr(cond)
      thenLabel <- getNextLabel("if.then")
      endLabel  <- getNextLabel("if.end")
      _ <- elseBranch match {
        case Some(elseStmt) => for {
          elseLabel <- getNextLabel("if.else")
          _         <- emitInstr(s"  br i1 $condReg, label %$thenLabel, label %$elseLabel")
          _         <- emitLabel(thenLabel)
          _         <- withScope(genStmt(thenBranch))
          _         <- emitBrAndLabel(endLabel, elseLabel)
          _         <- withScope(genStmt(elseStmt))
          _         <- emitBrAndLabel(endLabel, endLabel)
        } yield ()

        case None =>
          emitInstr(s"  br i1 $condReg, label %$thenLabel, label %$endLabel") *>
          emitLabel(thenLabel) *>
          withScope(genStmt(thenBranch)) *>
          emitBrAndLabel(endLabel, endLabel)
      }
    } yield ()

    case TypedStmt.While(cond, body) => for {
      condLabel <- getNextLabel("while.cond")
      bodyLabel <- getNextLabel("while.body")
      endLabel  <- getNextLabel("while.end")

      _       <- emitInstr(s"  br label %$condLabel")
      _       <- emitLabel(condLabel)
      condReg <- genExpr(cond)
      _       <- emitInstr(s"  br i1 $condReg, label %$bodyLabel, label %$endLabel")
      _       <- emitLabel(bodyLabel)

      _       <- withScope(withLoop(condLabel, endLabel)(genStmt(body)))
      _       <- emitBrAndLabel(condLabel, endLabel)
    } yield ()

    case TypedStmt.Break => for {
      endLabel <- inspect(_.loopStack.head._2)
      _        <- emitInstr(s"  br label %$endLabel")
    } yield ()

    case TypedStmt.Continue => for {
      condLabel <- inspect(_.loopStack.head._1)
      _         <- emitInstr(s"  br label %$condLabel")
    } yield ()
  }

  private def tryFoldConstants(lhs: String, op: Token, rhs: String, tpe: Type): Option[String] =
    if (tpe.isInt) {
      (lhs.toLongOption, rhs.toLongOption) match {
        case (Some(rawX), Some(rawY)) =>
          val x = truncInt(rawX, tpe)
          val y = truncInt(rawY, tpe)
          op match {
            case _: Token.Plus => Some(truncInt(x + y, tpe).toString)
            case _: Token.Minus => Some(truncInt(x - y, tpe).toString)
            case _: Token.Mult => Some(truncInt(x * y, tpe).toString)
            case _: Token.Div => Try(truncInt(x / y, tpe)).map(_.toString).toOption
            case _: Token.Mod => Try(truncInt(x % y, tpe)).map(_.toString).toOption
            case _: Token.Eq => Some(if (x == y) "true" else "false")
            case _: Token.Ne => Some(if (x != y) "true" else "false")
            case _: Token.Lt => Some(if (x < y) "true" else "false")
            case _: Token.Gt => Some(if (x > y) "true" else "false")
            case _: Token.Le => Some(if (x <= y) "true" else "false")
            case _: Token.Ge => Some(if (x >= y) "true" else "false")
            case _ => None
          }
        case _ => None
      }
    } else if (tpe == Type.Bool) {
      (lhs, rhs) match {
        case ("true" | "false", "true" | "false") => op match {
          case _: Token.Eq => Some(if (lhs == rhs) "true" else "false")
          case _: Token.Ne => Some(if (lhs != rhs) "true" else "false")
          case _ => None
        }
        case _ => None
      }
    } else None
}
