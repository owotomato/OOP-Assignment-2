package a2.analysis

import a2.model.FoodOrder

/** Common contract for all food-order analyses (subtype polymorphism).
  *
  * Implementations compute pure data results without performing any I/O or
  * string formatting.
  *
  * @tparam R
  *   the result type produced by this analysis
  */
trait Analysis[+R]:

  /** Short section identifier for this analysis (e.g., `"Q1"`). */
  def name: String

  /** Executes this analysis over the accepted food-order rows.
    *
    * @param rows
    *   accepted food orders loaded from the input dataset
    * @return
    *   pure data result of type `R`
    */
  def run(rows: Seq[FoodOrder]): R

/** A single ranked entity entry produced by a Top-N analysis.
  *
  * @param rank
  *   1-based rank position
  * @param name
  *   entity name
  * @param value
  *   aggregated metric value
  */
final case class RankedEntry(rank: Int, name: String, value: Double)

/** A single grouped aggregate entry produced by a Group Aggregate analysis.
  *
  * @param key
  *   group key
  * @param value
  *   aggregated metric value for the group
  */
final case class GroupAggregateEntry(key: String, value: Double)

/** A single entity entry matching a Two-Conditions analysis.
  *
  * @param name
  *   entity name
  * @param attr1
  *   first aggregated attribute (e.g., mean order cost)
  * @param attr2
  *   second aggregated attribute (e.g., mean delivery time)
  */
final case class TwoConditionEntry(name: String, attr1: Double, attr2: Double)

/** A single period-over-period percentage change entry.
  *
  * @param period
  *   label of the current period
  * @param changePercent
  *   percentage change relative to the previous period, or `None` when the
  *   previous period total is zero
  */
final case class PeriodChangeEntry(period: String, changePercent: Option[Double])

/** Sealed hierarchy of structured, pure-data results returned by analyses. */
sealed trait AnalysisResult

/** Companion object containing concrete [[AnalysisResult]] variants. */
object AnalysisResult:

  /** Result of a Top-N analysis (Q1). */
  final case class TopNResult(entries: Seq[RankedEntry]) extends AnalysisResult

  /** Result of a Group Aggregate analysis (Q2). */
  final case class GroupAggregateResult(entries: Seq[GroupAggregateEntry]) extends AnalysisResult

  /** Result of a Two-Conditions analysis (Q3). */
  final case class TwoConditionsResult(entries: Seq[TwoConditionEntry]) extends AnalysisResult

  /** Result of a Period Change analysis (Q4). */
  final case class PeriodChangeResult(entries: Seq[PeriodChangeEntry]) extends AnalysisResult

/** Composable, type-safe sequence query abstraction transforming a `Seq[A]` into
  * a `Seq[B]`.
  *
  * @tparam A
  *   contravariant input element type
  * @tparam B
  *   covariant output element type
  */
trait Query[-A, +B]:
  self =>

  /** Evaluates this query on the given input sequence.
    *
    * @param rows
    *   input sequence
    * @return
    *   transformed output sequence
    */
  def apply(rows: Seq[A]): Seq[B]

  /** Transforms each output element using the supplied function.
    *
    * @param f
    *   element transformation function
    * @tparam C
    *   resulting output element type
    * @return
    *   a new query applying `this` and mapping each result with `f`
    */
  def map[C](f: B => C): Query[A, C] =
    Query(rows => self(rows).map(f))

  /** Retains only output elements that satisfy the predicate.
    *
    * @param pred
    *   predicate retained elements must satisfy
    * @return
    *   a new query whose output contains only matching elements
    */
  def filter(pred: B => Boolean): Query[A, B] =
    Query(rows => self(rows).filter(pred))

  /** Composes this query sequentially with another query.
    *
    * @param next
    *   query consuming this query's output sequence
    * @tparam C
    *   final output element type
    * @return
    *   a composed query applying `this` and then `next`
    */
  def andThen[C](next: Query[B, C]): Query[A, C] =
    Query(rows => next(self(rows)))

/** Factory methods and combinators for constructing [[Query]] instances. */
object Query:

  /** Lifts a sequence-to-sequence function into a [[Query]].
    *
    * @param f
    *   transformation function
    * @tparam A
    *   input element type
    * @tparam B
    *   output element type
    * @return
    *   a query delegating to `f`
    */
  def apply[A, B](f: Seq[A] => Seq[B]): Query[A, B] =
    new Query[A, B]:
      def apply(rows: Seq[A]): Seq[B] = f(rows)

  /** Identity query returning its input sequence unchanged.
    *
    * @tparam A
    *   input and output element type
    * @return
    *   identity query
    */
  def identity[A]: Query[A, A] =
    Query(rows => rows)

  /** Query that sorts elements by a sort key.
    *
    * @param keyFn
    *   sort-key extractor
    * @tparam A
    *   element type
    * @tparam K
    *   sort-key type with an implicit `Ordering`
    * @return
    *   a query sorting its input sequence by `keyFn`
    */
  def sortBy[A, K: Ordering](keyFn: A => K): Query[A, A] =
    Query(_.sortBy(keyFn))
