package inca.ir.analysis.demand

import inca.ir.analysis.base.effect.{BaseIRException, BaseIRFailure}
import inca.ir.analysis.base.interpreter.*
import inca.ir.analysis.base.ordering.BaseEqOps
import inca.ir.analysis.base.values.*
import inca.ir.analysis.{RelationOps, SupplementaryTable}
import inca.ir.extension.arithmetic.analysis as irarith
import sturdy.data.{MayJoin, WithJoin}
import sturdy.effect.except.{Except, JoinedExcept}
import sturdy.effect.failure.CollectedFailures
import sturdy.effect.{EffectStack, TrySturdy}
import sturdy.fix
import sturdy.fix.StackConfig.StackedStates
import sturdy.fix.{HasFixpointCache, StackConfig}
import sturdy.values.*
import sturdy.values.MaybeChanged.Unchanged
import sturdy.values.booleans.{BooleanBranching, BooleanOps, ToppedBooleanBranching, ToppedBooleanOps}
import sturdy.values.ordering.EqOps

// Implicits
import inca.ir.analysis.base.effect.{IRException, IRFailure}
import inca.ir.analysis.base.interpreter.{CCombineFixOut, FiniteFixIn}
import inca.ir.analysis.base.values.JoinRV
import sturdy.data.given
import sturdy.values.booleans.ConcreteBooleanBranching
import sturdy.values.exceptions.PowersetExceptional
import sturdy.values.given

class IRDemandAbstractInterpreter(val logTraversalTrace: Boolean = false,
                                  val logControlEvents: Boolean = false,
                                  override val interRelational: Boolean = true)
  extends BaseGenericDemandInterpreter[Value, Topped[Boolean], AbstractRelation, Powerset[BaseIRException], WithJoin]
    with irarith.interpreter.DemandAbstractInterpreter {

  var demandEffect: DemandEffect = new DemandEffect {
    var state: Map[DemandPattern, Powerset[DemandPrefix]] = Map(): Map[DemandPattern, Powerset[DemandPrefix]]
    var currentPrefix: DemandPrefix = DemandPrefix(Seq())
    var currentPattern: Option[DemandPattern] = None
  }
  type RV = AbstractRelation


  private class IRJoinV extends Join[Value] with BaseJoinV:
    override def apply(lhs: Value, rhs: Value): MaybeChanged[Value] =
      MaybeChanged(combine(lhs, rhs), lhs)

  private class IRMeetV(using except: Except[BaseIRException, ?, ?]) extends BaseMeetV(using except)
  private class IREqOps(using boolOps: BooleanOps[Topped[Boolean]]) extends BaseEqOps

  given Meet[Value] = IRMeetV(using except)

  override val relationOps: RelationOps[Value, Topped[Boolean], AbstractRelation] = new AbstractRelationOps(using except)
  override lazy val boolOps: BooleanOps[Topped[Boolean]] = ToppedBooleanOps

  given BooleanOps[Topped[Boolean]] = boolOps

  override val branchOps: BooleanBranching[Topped[Boolean], AbstractRelation] = new ToppedBooleanBranching[Boolean, RV]
  override lazy val eqOps: EqOps[Value, Topped[Boolean]] = new IREqOps

  given EqOps[Value, Topped[Boolean]] = eqOps

  override lazy val failure: CollectedFailures[BaseIRFailure] = new CollectedFailures
  override val mayJoinV: WithJoin[Value] = implicitly
  override lazy val topV: Value = Value.Top

  var looper: HasFixpointCache[FixIn, FixOut[Value, AbstractRelation]] = null

  def setLooper[A <: HasFixpointCache[FixIn, FixOut[Value, AbstractRelation]]](a: A): A =
    looper = a
    a

  override def getIDB: Map[String, AbstractRelation] =
    val collected = looper.getCache.collect {
      case (FixIn.EnterRelation(rel, adorn), TrySturdy.Success(FixOut.Relation(rv))) => (rel.name.name, adorn) -> rv
    }
    val reduced = collected.groupBy(_._1._1).view.mapValues { m =>
      m.values.reduce((r1, r2) => Join(r1, r2).get)
    }.toMap
    reduced

  given Join[Value] = new IRJoinV

  override implicit val joinRV: Join[AbstractRelation] =
    JoinRV(using summon[Join[Value]], boolOps, eqOps)

  given Widen[AbstractRelation] with
    override def apply(lhs: AbstractRelation, rhs: AbstractRelation): MaybeChanged[AbstractRelation] =
      joinRV(lhs, rhs)

  override lazy val mayJoinRV: MayJoin.WithJoin[AbstractRelation] = MakeJoined(using joinRV, effects)
  override lazy val except: Except[BaseIRException, Powerset[BaseIRException], WithJoin] =
    new JoinedExcept(using PowersetExceptional[BaseIRException])

  override lazy val supplementaryTable: SupplementaryTable[AbstractRelation] = new AbstractSupplementaryTable[RV]() {
    override def initialTable: RV = AbstractRelation(Seq(), Seq(), Topped.Actual(false))
  }


  override implicit def mayJoinUnit: WithJoin[Unit] = implicitly

  /*class AnalysisAnnotator
    extends BaseAnalysisAnnotator[Value, RV, Value]
      with irarith.logger.AnalysisAnnotator[Value, RV, Value]
      with irdata.logger.AnalysisAnnotator[Value, RV, Value]
      with irstr.logger.AnalysisAnnotator[Value, RV, Value]
      with iragg.logger.AnalysisAnnotator[Value, RV, Value]
      with irtuple.logger.AnalysisAnnotator[Value, RV, Value]
      with irbool.logger.AnalysisAnnotator[Value, RV, Value]
      with irdemand.logger.AnalysisAnnotator[Value, RV, Value]
      with irnot.logger.AnalysisAnnotator[Value, RV, Value]
      with irdisjcuntion.logger.AnalysisAnnotator[Value, RV, Value]
      with irblock.logger.AnalysisAnnotator[Value, RV, Value]
      with irdatamatch.logger.AnalysisAnnotator[Value, RV, Value]
      with irset.logger.AnalysisAnnotator[Value, RV, Value]
      with irmap.logger.AnalysisAnnotator[Value, RV, Value]
      with irimpure.logger.AnalysisAnnotator[Value, RV, Value]:

    override def exit(dom: FixIn, codom: TrySturdy[FixOut[Value, RV]]): Unit = (dom, codom.get) match

      super.exit(dom, codom)

    override def extractColumns(rv: RV): Seq[String] =
      relationOps.columns(rv)

    override def extractTermValue(supName: SupColumn, rv: RV): Option[Value] =
      if (relationOps.hasColumn(rv, supName))
        val termTRV = relationOps.project(rv, Seq(supName))
        termTRV match
          case AbstractRelation.Empty(cs) => None
          case AbstractRelation.NonEmpty(cs, rows, emp) =>
            assert(rows.size == 1)
            Some(rows.head)
      else
        None

  val analysisAnnotator = new AnalysisAnnotator*/

  private val stackConfig: StackConfig = StackedStates(
    readPriorOutput = true,
    storeNonrecursiveOutput = true,
    storeIntermediateOutput = true
  ).withObservers(
    /*if (logControlEvents)
      Seq(triggerControlEvent)
    else*/
    Seq()
  )
  override val fixpoint: EffectStack ?=> fix.Fixpoint[FixIn, FixOut[Value, RV]] =
    val fixPt =
      fix.filter(
        (in: FixIn) => in match
          case _: FixIn.EnterRelation => true
          case _ => false,
        fix.notContextSensitive[FixIn, FixOut[Value, RV], fix.Combinator[FixIn, FixOut[Value, RV]]](
          setLooper(fix.iter.innermost[FixIn, FixOut[Value, RV], Unit](stackConfig))
        )
      )
    fixPt.fixpoint
    
}
