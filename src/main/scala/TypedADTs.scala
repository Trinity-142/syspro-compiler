enum TypedTopDecl {
  case FuncDecl(name: String, params: List[(String, Type)], returnType: Type, body: List[TypedStmt])
  case ExternDecl(name: String, params: List[Type], returnType: Type)
}

enum TypedStmt {
  case Decl(name: String, tpe: Type, value: TypedExpr)
  case Assign(name: String, tpe: Type, value: TypedExpr)
  case Return(expr: Option[TypedExpr])
  case ExprStmt(expr: TypedExpr)
  case If(cond: TypedExpr, thenBranch: TypedStmt, elseBranch: Option[TypedStmt])
  case While(cond: TypedExpr, body: TypedStmt)
  case Break
  case Continue
  case Block(stmts: List[TypedStmt])
}

enum TypedExpr(val tpe: Type) {
  case IntLiteral(value: Long, override val tpe: Type)                              extends TypedExpr(tpe)
  case BoolLiteral(value: Boolean)                                                  extends TypedExpr(Type.Bool)
  case StringLiteral(value: String)                                                 extends TypedExpr(Type.String)
  case Ident(name: String, override val tpe: Type)                                  extends TypedExpr(tpe)
  case Binary(left: TypedExpr, op: Token, right: TypedExpr, override val tpe: Type) extends TypedExpr(tpe)
  case Unary(op: Token, expr: TypedExpr, override val tpe: Type)                    extends TypedExpr(tpe)
  case Call(name: String, args: List[TypedExpr], override val tpe: Type)            extends TypedExpr(tpe)
  case Cast(targetType: Type, expr: TypedExpr)                                      extends TypedExpr(targetType)
}
