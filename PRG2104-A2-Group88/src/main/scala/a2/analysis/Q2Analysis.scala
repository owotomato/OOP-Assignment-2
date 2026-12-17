package a2.analysis

import a2.model.FoodOrder

/** Q2 analysis: Median order cost per cuisine type.
  *
  * Groups accepted orders by `cuisineType`, computes the median of
  * `costOfOrder` for each group, and sorts groups alphabetically by
  * `cuisineType`.
  */
object Q2Analysis extends Analysis[AnalysisResult.GroupAggregateResult]:

  /** Section name for Q2. */
  override val name: String = "Q2"

  private val medianByCuisine: Query[FoodOrder, GroupAggregateEntry] =
    Query { orders =>
      CollectionHelpers
        .groupAndAggregate(orders)(_.cuisineType)(group => CollectionHelpers.median(group.map(_.costOfOrder)))
        .toSeq
        .collect { case (cuisine, Some(med)) => GroupAggregateEntry(cuisine, med) }
    }

  /** Composed query executing Q2 end-to-end. */
  val query: Query[FoodOrder, GroupAggregateEntry] =
    medianByCuisine.andThen(Query.sortBy(_.key))

  /** Runs Q2 over the given food orders.
    *
    * @param rows
    *   accepted food orders
    * @return
    *   median order cost per cuisine type, sorted alphabetically
    */
  override def run(rows: Seq[FoodOrder]): AnalysisResult.GroupAggregateResult =
    AnalysisResult.GroupAggregateResult(query(rows))
