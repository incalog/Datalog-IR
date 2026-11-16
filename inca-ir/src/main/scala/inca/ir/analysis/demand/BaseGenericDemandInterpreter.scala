package inca.ir.analysis.demand

import inca.ir
import inca.ir.analysis.RelationOps
import inca.ir.analysis.base.interpreter.Adorn.b
import inca.ir.{Arg, Atom, Body, Call, Name, Param, Ref, Relation, RelationBase, TermArg, Var, WildcardArg, name2string}
import inca.ir.analysis.base.interpreter.{Adorn, Adornment, BaseGenericInterpreter, FixIn}
import inca.ir.extension.aggregate.AggregateColumnArg
import sturdy.data.MayJoin
import sturdy.effect.{Effect, EffectList, EffectStack}
import sturdy.values.{Finite, Join, MaybeChanged, Powerset, Widen}


trait BaseGenericDemandInterpreter[V, B, RV,  ExcV, J[_] <: MayJoin[?]] extends BaseGenericInterpreter[V, B, RV,  ExcV, J] {

  case class DemandPrefix(atoms: Seq[ir.Atom]):
    def appended(atom: Atom): DemandPrefix = DemandPrefix(this.atoms :+ atom)
  given Finite[DemandPrefix] with {}

  case class DemandPattern(relation: ir.Relation, adornment: Adornment):
    override def toString: String = s"${relation.name}_${adornment}"
  given Finite[DemandPattern] with {}


  trait DemandEffect extends Effect:
    override type State = Map[DemandPattern, Powerset[DemandPrefix]]
    var state: State
    var currentPrefix: DemandPrefix
    var currentPattern: Option[DemandPattern]

    override def setState(st: Map[DemandPattern, Powerset[DemandPrefix]]): Unit =
      state = st

    override def toString: String =
      state
        .map { case (demandPattern, demandPrefix) =>
          val patternName = demandPattern.relation.name
          val adornment = demandPattern.adornment

          val boundArgs =
            adornment.as.filter(_== b)
              .indices
              .map { i => f"$patternName%s_${adornment}#$i" }
              .mkString(",")

          val head = f"$patternName%s_${adornment}($boundArgs)"
          val body =
            demandPrefix.set
              .map(_.atoms)
              .mkString("\n         ")

          f"$head :- $body"
        }
        .toSeq
        .mkString("\n")

    override def getState: Map[DemandPattern, Powerset[DemandPrefix]] = state

    override def setBottom: Unit = state = Map()

    def enterRelation(rel: ir.Relation, adorn: Adornment): Unit = {
      val pattern = DemandPattern(rel, adorn)
      currentPattern = Some(pattern)
    }

    def enterBody(): Unit =
      currentPrefix = DemandPrefix(Seq())

    def finishedAtom(a: ir.Atom): Unit =
      currentPrefix = currentPrefix.appended(a)

    def beforeEvalCall( rel: ir.Relation, adornment: Adornment, args: Seq[Arg]): Unit = {


      val boundArgs = args.zip(adornment.as).filter(_._2 == b).map(_._1)
      //todo check if this is really just one var
      val boundArgVars: Seq[Var] = boundArgs.map(_.vars.head)
      //todo: clean this up
      val demandPatternString: String = DemandPattern(rel, adornment).toString
      val inputRelationVars: Seq[Var] = boundArgs.indices.map((i: Int) => Var(Name(s"$demandPatternString#$i")))


      val demandPrefix = makeDemandPrefix(boundArgVars, inputRelationVars)
      val demandPattern : DemandPattern = DemandPattern(rel, adornment)
      join(state, Map(demandPattern -> Powerset(demandPrefix))) match {
        case MaybeChanged.Changed(a) => state = a
        case MaybeChanged.Unchanged(a) => //nothing
      }
    }


    private def makeDemandPrefix(oldArgs : Seq[Var], newArgs: Seq[Var]): DemandPrefix =
      val pattern = currentPattern.get
      val callerInputName = ir.Name( s"input_${pattern.adornment}_${pattern.relation.name}")
      val boundIndices = pattern.adornment.as.zipWithIndex.filter(_._1 == b).map(_._2)
      val callerInputArgs = boundIndices.map(pattern.relation.params).map{(param: Param) => TermArg(ir.Var(param.name))}
      val callerInputRelation = ir.Call(callerInputName, callerInputArgs)

//      val z = x.map(_.vars).zip(y.map(_.vars)).map(())
      val atms: Seq[Atom] = oldArgs.zip(newArgs).map((v1: Var, v2: Var) => ir.Eq(v1, v2))
      DemandPrefix(atms ++ (callerInputRelation +: currentPrefix.atoms))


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

  var demandEffect: DemandEffect

  override val effects: EffectStack =
    new EffectStack(EffectList(supplementaryTable, failure, except, demandEffect), {
      case _: FixIn.EnterRelation => EffectList(supplementaryTable)
    }, {
      case _: FixIn.EnterRelation => EffectList(except, failure)
    })

  override def evalAtomOpen(at: Atom)(using Fixed): Unit = {
    at match {
      case Call(ref, args, neg) =>
        val adorn: Adornment = getAdornments(args)
        val rel: Relation = getRelation(ref)
        demandEffect.beforeEvalCall(rel, adorn, args)
      case _ => //nothing
    }
    super.evalAtomOpen(at)
    demandEffect.finishedAtom(at)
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
      //            case AggregateColumnArg(t) => ???
      case TermArg(t) if (t.vars.forall((v: Var) =>
        relationOps.hasColumn(supplementaryTable.getTable, v.name))) => Adorn.b
      case WildcardArg() => Adorn.f
      case _ => Adorn.f
    })
    adorn
  }

  override def evalBodyOpen(b: Body, paramNames: Seq[String])(using rec: Fixed): (RV, RV) = {
    demandEffect.enterBody()
    super.evalBodyOpen(b, paramNames)
  }

  override def evalRelationOpen(r: Relation, adorn: Adornment)(using Fixed): RV = {
    val snapshotPrefix = demandEffect.currentPrefix
    val snapshotPattern = demandEffect.currentPattern
    demandEffect.enterRelation(r, adorn)
    val returnValue = super.evalRelationOpen(r, adorn)
    demandEffect.currentPrefix = snapshotPrefix
    demandEffect.currentPattern = snapshotPattern
    returnValue
  }
}
