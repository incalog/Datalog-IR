package inca.ir.optimize

import inca.ir
import inca.util.{Memoize, memoize}
import inca.ir.Hint.preserveHints
import inca.ir.analysis.IRConstantAbstractInterpreter
import inca.ir.analysis.base.interpreter.Adorn.b
import inca.ir.analysis.base.interpreter.Adornment
import inca.ir.analysis.base.ordering.BaseEqOps
import inca.ir.analysis.base.values.{AbstractRelation, Value}
import inca.ir.analysis.demand.IRDemandAbstractInterpreter
import inca.ir.{Arg, Atom, Body, Call, Cast, Eq, ExtensionalRelation, ModuleEntry, Name, Param, Ref, RefByName, Relation, Term, TermArg, TermType, Type, Var, WildcardArg, string2name}
import inca.ir.extension.arithmetic as irarith
import inca.ir.extension.string as irstr
import inca.ir.extension.data as irdata
import inca.ir.extension.aggregate as iragg
import inca.ir.extension.demand as irdemand
import inca.ir.extension.bool as irbool
import inca.ir.extension.block as irblock
import inca.ir.extension.tuple as irtuple
import inca.ir.extension.set as irset
import inca.ir.extension.map as irmap
import inca.ir.extension.datamatch as irdatamatch
import inca.ir.extension.disjunction as irdisjunction
import inca.ir.analysis.{AbstractEdbConfig, EdbConfig}
import inca.ir.hints.MainHint
import sturdy.values.Topped
import inca.ir.analysis.demand
import inca.ir.extension.aggregate.AggregateColumnArg
import inca.ir.typing.Mode.Binding

trait DemandIROptimizer(val interRelational: Boolean) extends BaseIROptimizer[Value, AbstractRelation, Value]:
  override def name: String =
    if (interRelational)
      "AI Demand Transformation (inter)"
    else
      "AI Demand Transformation (intra)"

  override val abstractInterpreter: IRDemandAbstractInterpreter = new IRDemandAbstractInterpreter()

  var demandEffect: abstractInterpreter.DemandEffect = abstractInterpreter.demandEffect


  override def analyzeProgram(modules: Seq[ir.Module]): Unit = {
    super.analyzeProgram(modules)
    demandEffect = abstractInterpreter.demandEffect
  }


  override def visitRelation(relation: Relation): Seq[Relation] =
    val demandPatterns = demandEffect.state.keys.filter(_._1 == relation)
    if(demandPatterns.isEmpty){return Seq()}
    // create a new relation for every demandPattern with a call to the associated input relation
    val newBodies : Seq[Body] = demandPatterns.flatMap {(demandPattern: abstractInterpreter.DemandPattern) =>

      def addInputRelationToBody(body: Body): Body = preserveHints(body){
        Body(createInputRelationCall(demandPattern) +: body.atoms)
      }

      relation.bodies.map(addInputRelationToBody)
    }.toSeq

    val newRelation = preserveHints(relation) {Relation(relation.name, relation.params, newBodies)}

  // create the input relations
    val inputRelations = demandPatterns.map(createInputRelation)

    Seq(newRelation) ++ inputRelations


  private def createInputRelation(demandPattern: abstractInterpreter.DemandPattern): Relation = {
    val name: Name = getInputRelationName(demandPattern.relation, demandPattern.adornment)
    val paramTypes: Seq[Type] = demandPattern.relation.params
          .map(_.ty)
          .zip(demandPattern.adornment.as)
          .filter(_._2 == b).map(_._1)
    val params: Seq[Param] = paramTypes.zipWithIndex.map((ty, i) => Param(Name(s"$demandPattern#$i"), ty))
    val bodies: Seq[Body] = demandEffect
      .getState
      .getOrElse(demandPattern, throw new RuntimeException("No value present"))
      .set
      .map(_.atoms)
      .map(Body(_))
      .toSeq

    Relation(name, params, bodies)
  }

  private def createInputRelationCall(demandPattern: abstractInterpreter.DemandPattern): ir.Call = {
    val name: Name = getInputRelationName(demandPattern.relation, demandPattern.adornment)

    val args: Seq[Arg] = demandPattern.relation.params
      .zip(demandPattern.adornment.as)
      .filter(_._2 == b)
      .map(_._1)
      .map((param: Param) => TermArg(ir.Var(param.name).typed(TermType(param.ty, Binding))))

    Call(name, args)
  }

  private def getInputRelationName(relation: Relation, adornment: Adornment): Name = s"input_${adornment}_${relation.name}"


  override def getTermResult(term: Term): Set[Value] = Set()

  override def getBodyResult(body: Body): Set[AbstractRelation] = Set()

  override def getRelationResult(relation: Relation): Set[AbstractRelation] = Set()


class IRDemandOptimizer(
                           override val computeControlEvents: Boolean,
                           override val interRelational: Boolean = false,
                           override val edbConfig: EdbConfig[AbstractRelation] = AbstractEdbConfig.default
                         )
  extends DemandIROptimizer(interRelational)

