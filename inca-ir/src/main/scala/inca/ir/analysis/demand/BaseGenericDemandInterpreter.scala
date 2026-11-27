package inca.ir.analysis.demand

import inca.ir
import inca.ir.analysis.base.interpreter.Adorn.b
import inca.ir.{Arg, Atom, Body, Call, Name, Param, Ref, Relation, RelationBase, TermArg, TermType, Var, WildcardArg, name2string}
import inca.ir.analysis.base.interpreter.{Adorn, Adornment, BaseGenericInterpreter, FixIn}
import inca.ir.extension.aggregate.AggregateColumnArg
import inca.ir.typing.Mode.{Binding, Bound}
import sturdy.data.MayJoin
import sturdy.effect.{Effect, EffectList, EffectStack}
import sturdy.values.{Finite, Join, MaybeChanged, Powerset, Widen}


trait BaseGenericDemandInterpreter[V, B, RV,  ExcV, J[_] <: MayJoin[?]] extends BaseGenericInterpreter[V, B, RV,  ExcV, J] {

  case class DemandPrefix(atoms: Seq[ir.Atom]):
    def appended(atom: Atom): DemandPrefix = DemandPrefix(this.atoms :+ atom)
  given Finite[DemandPrefix] with {}

  case class DemandPattern(relation: ir.Relation, adornment: Adornment):
    override def toString: String = s"${relation.name}_$adornment"
  given Finite[DemandPattern] with {}

  trait DemandEffect extends Effect:
    override type State = Map[DemandPattern, Powerset[DemandPrefix]]
    var state: State
    var currentPrefix: DemandPrefix

    def scoped[A](f: => A): A = {
      val snapshot = currentPrefix
      try {
        val a = f
        a
      } finally {
        currentPrefix = snapshot
      }
    }

    override def setState(st: Map[DemandPattern, Powerset[DemandPrefix]]): Unit = state = st

    override def getState: Map[DemandPattern, Powerset[DemandPrefix]] = state

    override def toString: String =
      state
        .map { case (demandPattern, demandPrefix) =>
          val patternName = demandPattern.relation.name
          val adornment = demandPattern.adornment

          val boundArgs =
            adornment.as.filter(_ == b)
              .indices
              .map { i => f"$patternName%s_$adornment#$i" }
              .mkString(",")

          val head = f"$patternName%s_$adornment($boundArgs)"
          val body =
            demandPrefix.set
              .map(_.atoms)
              .mkString("\n         ")

          f"$head :- $body"
        }
        .toSeq
        .mkString("\n")

    override def setBottom: Unit = state = Map()

    override def join: Join[State] = (left: State, right: State) =>
      val merged = right.foldLeft(left) {
        case (acc, (pattern, prefixes)) =>
          val combined = acc.get(pattern) match
            case Some(existing) => Powerset(existing.set ++ prefixes.set)
            case None => prefixes
          acc.updated(pattern, combined)
      }
      sturdy.values.MaybeChanged(merged, left)

    override def widen: Widen[State] = (v1: State, v2: State) => join(v1, v2)

    def enterRelation(rel: ir.Relation, adorn: Adornment): Unit = {
      def createInputCall = {
        val pattern = DemandPattern(rel, adorn)
        val callerInputName = ir.Name(s"input_${pattern.adornment}_${pattern.relation.name}")
        val boundIndices = pattern.adornment.as.zipWithIndex.filter(_._1 == b).map(_._2)
        val callerInputArgs = boundIndices.map(pattern.relation.params).map { (param: Param) =>
          TermArg(ir.Var(param.name).typed(TermType(param.ty, Binding)))
        }
        val callerInputCall = ir.Call(callerInputName, callerInputArgs)
        callerInputCall
      }
      val callerInputCall: Call = createInputCall

      currentPrefix = DemandPrefix(Seq(callerInputCall))
    }

    def finishedAtom(a: ir.Atom): Unit =
      currentPrefix = currentPrefix.appended(a)

    def beforeEvalCall( rel: ir.Relation, adornment: Adornment, args: Seq[Arg]): Unit = {
      val demandPrefix = createDemandPrefix(rel, adornment, args)
      val demandPattern : DemandPattern = DemandPattern(rel, adornment)
      join(state, Map(demandPattern -> Powerset(demandPrefix))) match {
        case MaybeChanged.Changed(a) => state = a
        case MaybeChanged.Unchanged(a) => //nothing
      }
    }

    private def createDemandPrefix(rel: ir.Relation, adornment: Adornment, args: Seq[Arg]): DemandPrefix =
      val demandPatternString: String = DemandPattern(rel, adornment).toString
      val boundArgs = args.zip(adornment.as).filter(_._2 == b).map(_._1)
      val boundTermOptions: Seq[Option[ir.Term]] = boundArgs.map(arg2Term)
      val inputRelationVars: Seq[Var] = boundArgs.indices.map((i: Int) => Var(Name(s"$demandPatternString#$i")))
      val argEqAtms: Seq[Atom] = inputRelationVars.zip(boundTermOptions).flatMap {
        case (v1: Var, Some(t)) =>
          val ty = t.typ.getOrElse(throw new IllegalStateException(
            s"Term ${t} has no type (expected a type for bound variable ${v1.name} in demand pattern $demandPatternString)"))

          Some(ir.Eq(v1.typed(TermType(ty.ty, Bound)), t))
        case _ => None
      }
      DemandPrefix(currentPrefix.atoms ++ argEqAtms)


    private def arg2Term(arg: Arg): Option[ir.Term] = arg match {
      case AggregateColumnArg(t) => Some(t)
      case TermArg(t) => Some(t)
      case WildcardArg() => None
      case _ => None
    }

  var demandEffect: DemandEffect

  override val effects: EffectStack =
    new EffectStack(EffectList(supplementaryTable, failure, except, demandEffect), {
      case _: FixIn.EnterRelation => EffectList(supplementaryTable, demandEffect)
    }, {
      case _: FixIn.EnterRelation => EffectList(except, failure, demandEffect)
    })

  override def evalAtomOpen(at: Atom)(using Fixed): Unit = {
    at match {
      case Call(ref, args, neg) =>
        val adorn: Adornment = getAdornments(args)
        val rel: Relation = getRelation(ref)
        demandEffect.beforeEvalCall(rel, adorn, args)
      case _ => //nothing
    }
    try 
    super.evalAtomOpen(at)
    finally 
    demandEffect.finishedAtom(at)
  }

  override def evalBodyOpen(b: Body, paramNames: Seq[String])(using rec: Fixed): (RV, RV) = demandEffect.scoped {
    super.evalBodyOpen(b, paramNames)
  }

  override def evalRelationOpen(r: Relation, adorn: Adornment)(using Fixed): RV = demandEffect.scoped{
    demandEffect.enterRelation(r, adorn)
    super.evalRelationOpen(r, adorn)
  }

  override def evalModule(m: ir.Module)(using Fixed): Map[String, RV] = {
    val queryDemandState:  Map[DemandPattern, Powerset[DemandPrefix]] =
      entryPoints(m).map{(rel: Relation) =>
        val demandPattern = DemandPattern(rel, Adornment(rel.params.map(_ => Adorn.f)))
        val demandPrefix = DemandPrefix(Seq())
        demandPattern -> Powerset(demandPrefix)
      }.toMap
    demandEffect.setState(queryDemandState)
    super.evalModule(m)
  }

  private def getRelation(ref: Ref[? <: RelationBase]) = {
    ref.target match
      case Some(r: Relation) =>
        r
      case _ =>
        throw new IllegalStateException(s"Unresolved relation reference: ${ref.name}")
  }

  private def getAdornments(args: Seq[Arg]) = {
    val adorn: Adornment = Adornment(args.map {
      case AggregateColumnArg(t) if t.vars.forall((v: Var) =>
        relationOps.hasColumn(supplementaryTable.getTable, v.name)) => Adorn.b
      case TermArg(t) if t.vars.forall((v: Var) =>
        relationOps.hasColumn(supplementaryTable.getTable, v.name)) => Adorn.b
      case WildcardArg() => Adorn.f
      case _ => Adorn.f
    })
    adorn
  }
}
