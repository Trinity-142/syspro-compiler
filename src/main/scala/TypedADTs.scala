enum TypedTopDecl {
  case FuncDecl(name: String, params: List[(String, Type)], returnType: Type, body: List[TypedStmt])
  case ExternDecl(name: String, params: List[Type], returnType: Type)
  case StructDecl(name: String, fields: List[Type])
}

enum TypedStmt {
  case Decl(name: String, tpe: Type, value: Option[TypedExpr])
  case Assign(target: TypedLValue, value: TypedExpr)
  case Return(expr: Option[TypedExpr])
  case ExprStmt(expr: TypedExpr)
  case If(cond: TypedExpr, thenBranch: TypedStmt, elseBranch: Option[TypedStmt])
  case While(cond: TypedExpr, body: TypedStmt)
  case Break
  case Continue
  case Block(stmts: List[TypedStmt])
}

enum TypedExpr(val tpe: Type) {
  case IntLiteral(value: Long, intType: Type)                                 extends TypedExpr(intType)
  case BoolLiteral(value: Boolean)                                            extends TypedExpr(Type.Bool)
  case StringLiteral(value: String)                                           extends TypedExpr(Type.String)
  case Ident(name: String, varType: Type)                                     extends TypedExpr(varType)
  case Binary(left: TypedExpr, op: Token, right: TypedExpr, resultType: Type) extends TypedExpr(resultType)
  case Unary(op: Token, expr: TypedExpr, resultType: Type)                    extends TypedExpr(resultType)
  case Call(name: String, args: List[TypedExpr], returnType: Type)            extends TypedExpr(returnType)
  case Cast(targetType: Type, expr: TypedExpr)                                extends TypedExpr(targetType)
  case FieldAccess(base: TypedExpr, fieldIndex: Int, fieldType: Type)         extends TypedExpr(fieldType)
  case Subscript(base: TypedExpr, index: TypedExpr, elemType: Type)           extends TypedExpr(elemType)
}

enum TypedLValue(val tpe: Type) {
  case Var(name: String, varType: Type)                           extends TypedLValue(varType)
  case Field(base: TypedLValue, fieldIndex: Int, fieldType: Type) extends TypedLValue(fieldType)
  case Index(base: TypedLValue, index: TypedExpr, elemType: Type) extends TypedLValue(elemType)
}
