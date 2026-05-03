package fuselang.common

import scala.util.parsing.input.NoPosition
import Syntax._
import Syntax.Annotations._

object AstDump:

  def dump(p: Prog): String = ujson.write(progToJson(p), indent = 2)

  // ----- Helpers -----

  private def posJson(n: PositionalWithSpan): ujson.Value =
    if n.pos == NoPosition then ujson.Null
    else
      ujson.Obj(
        "line" -> ujson.Num(n.pos.line.toDouble),
        "column" -> ujson.Num(n.pos.column.toDouble),
        "span" -> ujson.Num(n.span.toDouble),
        "vspan" -> ujson.Num(n.vspan.toDouble)
      )

  private def typAnnotJson(t: TypeAnnotation): ujson.Value =
    t.typ match
      case Some(ty) => typeToJson(ty)
      case None => ujson.Null

  private def consumableJson(c: ConsumableAnnotation): ujson.Value =
    c.consumable match
      case Some(ShouldConsume) => ujson.Str("ShouldConsume")
      case Some(SkipConsume) => ujson.Str("SkipConsume")
      case None => ujson.Null

  private def attrsJson(c: Command): ujson.Value =
    ujson.Obj.from(
      c.attributes.toSeq.map { case (k, v) => k -> (ujson.Num(v.toDouble): ujson.Value) }
    )

  private def jsonArr[T](items: Iterable[T])(f: T => ujson.Value): ujson.Value =
    ujson.Arr.from(items.map(f))

  private def idMapToArr[V](m: Map[Id, V])(f: V => ujson.Value): ujson.Value =
    jsonArr(m.toSeq) { case (k, v) =>
      ujson.Obj("name" -> idToJson(k), "value" -> f(v))
    }

  private def opt[T](o: Option[T])(f: T => ujson.Value): ujson.Value =
    o.map(f).getOrElse(ujson.Null)

  // ----- Id -----

  private def idToJson(i: Id): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("Id"),
      "v" -> ujson.Str(i.v),
      "typ" -> typAnnotJson(i),
      "pos" -> posJson(i)
    )

  // ----- Type -----

  private def typeToJson(t: Type): ujson.Value =
    val obj: ujson.Obj = t match
      case _: TVoid => ujson.Obj("kind" -> ujson.Str("TVoid"))
      case _: TBool => ujson.Obj("kind" -> ujson.Str("TBool"))
      case TRational(v) =>
        ujson.Obj("kind" -> ujson.Str("TRational"), "value" -> ujson.Str(v))
      case _: TFloat => ujson.Obj("kind" -> ujson.Str("TFloat"))
      case _: TDouble => ujson.Obj("kind" -> ujson.Str("TDouble"))
      case TFixed(ltotal, lint, unsigned) =>
        ujson.Obj(
          "kind" -> ujson.Str("TFixed"),
          "ltotal" -> ujson.Num(ltotal.toDouble),
          "lint" -> ujson.Num(lint.toDouble),
          "unsigned" -> ujson.Bool(unsigned)
        )
      case TSizedInt(len, unsigned) =>
        ujson.Obj(
          "kind" -> ujson.Str("TSizedInt"),
          "len" -> ujson.Num(len.toDouble),
          "unsigned" -> ujson.Bool(unsigned)
        )
      case TStaticInt(v) =>
        ujson.Obj("kind" -> ujson.Str("TStaticInt"), "v" -> ujson.Str(v.toString))
      case TIndex(static, dynamic) =>
        ujson.Obj(
          "kind" -> ujson.Str("TIndex"),
          "static" -> ujson.Obj(
            "lo" -> ujson.Num(static._1.toDouble),
            "hi" -> ujson.Num(static._2.toDouble)
          ),
          "dynamic" -> ujson.Obj(
            "lo" -> ujson.Num(dynamic._1.toDouble),
            "hi" -> ujson.Num(dynamic._2.toDouble)
          )
        )
      case TFun(args, ret) =>
        ujson.Obj(
          "kind" -> ujson.Str("TFun"),
          "args" -> jsonArr(args)(typeToJson),
          "ret" -> typeToJson(ret)
        )
      case TRecType(name, fields) =>
        ujson.Obj(
          "kind" -> ujson.Str("TRecType"),
          "name" -> idToJson(name),
          "fields" -> idMapToArr(fields)(typeToJson)
        )
      case TAlias(name) =>
        ujson.Obj("kind" -> ujson.Str("TAlias"), "name" -> idToJson(name))
      case TArray(typ, dims, ports) =>
        ujson.Obj(
          "kind" -> ujson.Str("TArray"),
          "typ" -> typeToJson(typ),
          "dims" -> jsonArr(dims) { case (len, bank) =>
            ujson.Obj(
              "len" -> ujson.Num(len.toDouble),
              "bank" -> ujson.Num(bank.toDouble)
            )
          },
          "ports" -> ujson.Num(ports.toDouble)
        )
    obj("pos") = posJson(t)
    obj

  // ----- BOp -----

  private def bopToJson(b: BOp): ujson.Value =
    val kind = b match
      case _: EqOp => "EqOp"
      case _: CmpOp => "CmpOp"
      case _: BoolOp => "BoolOp"
      case _: NumOp => "NumOp"
      case _: BitOp => "BitOp"
    ujson.Obj(
      "kind" -> ujson.Str(kind),
      "op" -> ujson.Str(b.op),
      "pos" -> posJson(b)
    )

  // ----- ROp -----

  private def ropToJson(r: ROp): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("ROp"),
      "op" -> ujson.Str(r.op),
      "pos" -> posJson(r)
    )

  // ----- Expr -----

  private def exprToJson(e: Expr): ujson.Value =
    val obj: ujson.Obj = e match
      case EInt(v, base) =>
        ujson.Obj(
          "kind" -> ujson.Str("EInt"),
          "v" -> ujson.Str(v.toString),
          "base" -> ujson.Num(base.toDouble)
        )
      case ERational(d) =>
        ujson.Obj("kind" -> ujson.Str("ERational"), "d" -> ujson.Str(d))
      case EBool(v) =>
        ujson.Obj("kind" -> ujson.Str("EBool"), "v" -> ujson.Bool(v))
      case EBinop(op, e1, e2) =>
        ujson.Obj(
          "kind" -> ujson.Str("EBinop"),
          "op" -> bopToJson(op),
          "e1" -> exprToJson(e1),
          "e2" -> exprToJson(e2)
        )
      case acc @ EArrAccess(id, idxs) =>
        ujson.Obj(
          "kind" -> ujson.Str("EArrAccess"),
          "id" -> idToJson(id),
          "idxs" -> jsonArr(idxs)(exprToJson),
          "consumable" -> consumableJson(acc)
        )
      case acc @ EPhysAccess(id, bankIdxs) =>
        ujson.Obj(
          "kind" -> ujson.Str("EPhysAccess"),
          "id" -> idToJson(id),
          "bankIdxs" -> jsonArr(bankIdxs) { case (bank, expr) =>
            ujson.Obj(
              "bank" -> ujson.Num(bank.toDouble),
              "expr" -> exprToJson(expr)
            )
          },
          "consumable" -> consumableJson(acc)
        )
      case EArrLiteral(idxs) =>
        ujson.Obj(
          "kind" -> ujson.Str("EArrLiteral"),
          "idxs" -> jsonArr(idxs)(exprToJson)
        )
      case ERecAccess(rec, fieldName) =>
        ujson.Obj(
          "kind" -> ujson.Str("ERecAccess"),
          "rec" -> exprToJson(rec),
          "fieldName" -> idToJson(fieldName)
        )
      case ERecLiteral(fields) =>
        ujson.Obj(
          "kind" -> ujson.Str("ERecLiteral"),
          "fields" -> idMapToArr(fields)(exprToJson)
        )
      case EApp(func, args) =>
        ujson.Obj(
          "kind" -> ujson.Str("EApp"),
          "func" -> idToJson(func),
          "args" -> jsonArr(args)(exprToJson)
        )
      case EVar(id) =>
        ujson.Obj("kind" -> ujson.Str("EVar"), "id" -> idToJson(id))
      case ECast(inner, castType) =>
        ujson.Obj(
          "kind" -> ujson.Str("ECast"),
          "e" -> exprToJson(inner),
          "castType" -> typeToJson(castType)
        )
    obj("typ") = typAnnotJson(e)
    obj("pos") = posJson(e)
    obj

  // ----- Suffix / View -----

  private def suffixToJson(s: Suffix): ujson.Value =
    val obj: ujson.Obj = s match
      case Aligned(factor, e) =>
        ujson.Obj(
          "kind" -> ujson.Str("Aligned"),
          "factor" -> ujson.Num(factor.toDouble),
          "e" -> exprToJson(e)
        )
      case Rotation(e) =>
        ujson.Obj("kind" -> ujson.Str("Rotation"), "e" -> exprToJson(e))
    obj("pos") = posJson(s)
    obj

  private def viewToJson(v: View): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("View"),
      "suffix" -> suffixToJson(v.suffix),
      "prefix" -> opt(v.prefix)(p => ujson.Num(p.toDouble)),
      "shrink" -> opt(v.shrink)(s => ujson.Num(s.toDouble)),
      "pos" -> posJson(v)
    )

  // ----- CRange -----

  private def rangeToJson(r: CRange): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("CRange"),
      "iter" -> idToJson(r.iter),
      "castType" -> opt(r.castType)(typeToJson),
      "reversed" -> ujson.Bool(r.reversed),
      "s" -> ujson.Num(r.s.toDouble),
      "e" -> ujson.Num(r.e.toDouble),
      "u" -> ujson.Num(r.u.toDouble),
      "pos" -> posJson(r)
    )

  // ----- Command -----

  private def cmdToJson(c: Command): ujson.Value =
    val obj: ujson.Obj = c match
      case CPar(cmds) =>
        ujson.Obj("kind" -> ujson.Str("CPar"), "cmds" -> jsonArr(cmds)(cmdToJson))
      case CSeq(cmds) =>
        ujson.Obj("kind" -> ujson.Str("CSeq"), "cmds" -> jsonArr(cmds)(cmdToJson))
      case CLet(id, typ, e) =>
        ujson.Obj(
          "kind" -> ujson.Str("CLet"),
          "id" -> idToJson(id),
          "typ" -> opt(typ)(typeToJson),
          "e" -> opt(e)(exprToJson)
        )
      case CView(id, arrId, dims) =>
        ujson.Obj(
          "kind" -> ujson.Str("CView"),
          "id" -> idToJson(id),
          "arrId" -> idToJson(arrId),
          "dims" -> jsonArr(dims)(viewToJson)
        )
      case CSplit(id, arrId, factors) =>
        ujson.Obj(
          "kind" -> ujson.Str("CSplit"),
          "id" -> idToJson(id),
          "arrId" -> idToJson(arrId),
          "factors" -> jsonArr(factors)(f => ujson.Num(f.toDouble))
        )
      case CIf(cond, cons, alt) =>
        ujson.Obj(
          "kind" -> ujson.Str("CIf"),
          "cond" -> exprToJson(cond),
          "cons" -> cmdToJson(cons),
          "alt" -> cmdToJson(alt)
        )
      case CFor(range, pipeline, par, combine) =>
        ujson.Obj(
          "kind" -> ujson.Str("CFor"),
          "range" -> rangeToJson(range),
          "pipeline" -> ujson.Bool(pipeline),
          "par" -> cmdToJson(par),
          "combine" -> cmdToJson(combine)
        )
      case CWhile(cond, pipeline, body) =>
        ujson.Obj(
          "kind" -> ujson.Str("CWhile"),
          "cond" -> exprToJson(cond),
          "pipeline" -> ujson.Bool(pipeline),
          "body" -> cmdToJson(body)
        )
      case CDecorate(value) =>
        ujson.Obj("kind" -> ujson.Str("CDecorate"), "value" -> ujson.Str(value))
      case CUpdate(lhs, rhs) =>
        ujson.Obj(
          "kind" -> ujson.Str("CUpdate"),
          "lhs" -> exprToJson(lhs),
          "rhs" -> exprToJson(rhs)
        )
      case CReduce(rop, lhs, rhs) =>
        ujson.Obj(
          "kind" -> ujson.Str("CReduce"),
          "rop" -> ropToJson(rop),
          "lhs" -> exprToJson(lhs),
          "rhs" -> exprToJson(rhs)
        )
      case CReturn(exp) =>
        ujson.Obj("kind" -> ujson.Str("CReturn"), "exp" -> exprToJson(exp))
      case CExpr(exp) =>
        ujson.Obj("kind" -> ujson.Str("CExpr"), "exp" -> exprToJson(exp))
      case CBlock(cmd) =>
        ujson.Obj("kind" -> ujson.Str("CBlock"), "cmd" -> cmdToJson(cmd))
      case CEmpty =>
        ujson.Obj("kind" -> ujson.Str("CEmpty"))
    obj("attributes") = attrsJson(c)
    obj("pos") = posJson(c)
    obj

  // ----- Decl / Definition / Include -----

  private def declToJson(d: Decl): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("Decl"),
      "id" -> idToJson(d.id),
      "typ" -> typeToJson(d.typ),
      "pos" -> posJson(d)
    )

  private def defnToJson(d: Definition): ujson.Value =
    val obj: ujson.Obj = d match
      case FuncDef(id, args, retTy, bodyOpt) =>
        ujson.Obj(
          "kind" -> ujson.Str("FuncDef"),
          "id" -> idToJson(id),
          "args" -> jsonArr(args)(declToJson),
          "retTy" -> typeToJson(retTy),
          "body" -> opt(bodyOpt)(cmdToJson)
        )
      case RecordDef(name, fields) =>
        ujson.Obj(
          "kind" -> ujson.Str("RecordDef"),
          "name" -> idToJson(name),
          "fields" -> idMapToArr(fields)(typeToJson)
        )
    obj("pos") = posJson(d)
    obj

  private def includeToJson(i: Include): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("Include"),
      "backends" -> ujson.Obj.from(
        i.backends.toSeq.map { case (k, v) => k.toString -> (ujson.Str(v): ujson.Value) }
      ),
      "defs" -> jsonArr(i.defs)(defnToJson),
      "pos" -> posJson(i)
    )

  // ----- Prog -----

  def progToJson(p: Prog): ujson.Value =
    ujson.Obj(
      "kind" -> ujson.Str("Prog"),
      "includes" -> jsonArr(p.includes)(includeToJson),
      "defs" -> jsonArr(p.defs)(defnToJson),
      "decors" -> jsonArr(p.decors)(cmdToJson),
      "decls" -> jsonArr(p.decls)(declToJson),
      "cmd" -> cmdToJson(p.cmd),
      "pos" -> posJson(p)
    )
