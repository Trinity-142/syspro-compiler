object AstSerializer {
  private case class JsonNode(
    line: Int,
    column: Int,
    kind: String,
    elems: List[JsonNode] = Nil,
  )

  private def identNode(ident: Token): JsonNode =
    JsonNode(ident.line, ident.column, "Ident")
    
  private def paramNode(param: Param): JsonNode =
    JsonNode(param.line, param.column, "Param")

  private def exprNode(expr: Expr): JsonNode = expr match {
    case Expr.Binary(left, op, right) =>
      JsonNode(op.line, op.column, "BinOp", List(exprNode(left), exprNode(right)))

    case Expr.Unary(op, e) =>
      JsonNode(op.line, op.column, "Unary", List(exprNode(e)))

    case Expr.IntLiteral(_, token) =>
      JsonNode(token.line, token.column, "IntLiteral")

    case Expr.StringLiteral(_, token) =>
      JsonNode(token.line, token.column, "StringLiteral")

    case Expr.BoolLiteral(_, token) =>
      JsonNode(token.line, token.column, "BoolLiteral")

    case Expr.Ident(token) =>
      identNode(token)

    case Expr.Call(ident, args) =>
      JsonNode(ident.line, ident.column, "Call", identNode(ident) :: args.map(exprNode))

    case Expr.Cast(kw, targetType, inner) =>
      JsonNode(kw.line, kw.column, "Cast", List(exprNode(inner)))

    case Expr.ErrorExpr(token) =>
      JsonNode(token.line, token.column, "Error")
  }

  private def stmtNode(stmt: Stmt): JsonNode = stmt match {
    case Stmt.Decl(kw, ident, _, value) =>
      JsonNode(kw.line, kw.column, "Declare", identNode(ident) :: value.map(exprNode).toList)

    case Stmt.Return(kw, value) =>
      JsonNode(kw.line, kw.column, "Return", value.map(exprNode).toList)

    case Stmt.Assign(target, assign, value) =>
      JsonNode(assign.line, assign.column, "Assign", List(exprNode(target), exprNode(value)))

    case Stmt.If(kw, cond, thenBranch, elseBranch) =>
      val elems = exprNode(cond) :: stmtNode(thenBranch) :: elseBranch.map(stmtNode).toList
      JsonNode(kw.line, kw.column, "If", elems)

    case Stmt.While(kw, cond, body) =>
      JsonNode(kw.line, kw.column, "While", List(exprNode(cond), stmtNode(body)))

    case Stmt.Break(kw) =>
      JsonNode(kw.line, kw.column, "Break")

    case Stmt.Continue(kw) =>
      JsonNode(kw.line, kw.column, "Continue")

    case Stmt.Block(lbrace, stmts) =>
      JsonNode(lbrace.line, lbrace.column, "Block", stmts.map(stmtNode))

    case Stmt.ExprStmt(expr) =>
      exprNode(expr)

    case Stmt.ErrorStmt(token) =>
      JsonNode(token.line, token.column, "Error")
  }

  private def topDeclNode(decl: TopDecl): JsonNode = decl match {
    case TopDecl.FuncDecl(kw, ident, params, returnType, body) =>
      val elems = identNode(ident) :: params.map(paramNode) ::: List(stmtNode(body))
      JsonNode(kw.line, kw.column, "FuncDecl", elems)

    case TopDecl.ExternDecl(kw, ident, params, _) =>
      JsonNode(kw.line, kw.column, "ExternDecl", identNode(ident) :: params.map(paramNode))

    case TopDecl.ErrorDecl(token) =>
      JsonNode(token.line, token.column, "Error")
  }

  private def render(node: JsonNode, indent: Int, sb: StringBuilder): Unit = {
    val pad   = " " * indent
    val inner = " " * (indent + 2)

    sb.append(pad).append("{\n")
    sb.append(inner).append("\"line\": ").append(node.line).append(",\n")
    sb.append(inner).append("\"column\": ").append(node.column).append(",\n")
    sb.append(inner).append("\"kind\": \"").append(node.kind).append("\",\n")
    sb.append(inner).append("\"elems\": ")

    node.elems match {
      case Nil =>
        sb.append("[]\n")
      case head :: tail =>
        sb.append("[\n")
        render(head, indent + 2, sb)
        tail.foreach { elem =>
          sb.append(",\n")
          render(elem, indent + 2, sb)
        }
        sb.append("\n").append(inner).append("]\n")
    }

    sb.append(pad).append("}")
  }

  def toJson(decls: List[TopDecl]): String = {
    val (line, col) = decls.headOption.map(d => (d.line, d.column)).getOrElse((1, 1))
    val root = JsonNode(line, col, "Program", decls.map(topDeclNode))
    val sb = new StringBuilder
    render(root, 0, sb)
    sb.append("\n").toString
  }
}
