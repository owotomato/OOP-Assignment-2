package a2.analysis

import a2.model.FoodOrder

/** Q3 analysis: Two-conditions filter over restaurants (top 20% by mean order
  * cost with mean delivery time strictly below the entity-level mean).
  *
  * Groups accepted orders by `restaurantName`, computes `a1 = mean(costOfOrder)`
  * and `a2 = mean(deliveryTime)` per restaurant, computes `threshold = mean(a2)`
  * across all restaurants, selects the top `ceil(20% * entityCount)` restaurants
  * by `a1` descending (ties at 2 decimal places broken by `restaurantName`
  * ascending), and keeps those with `a2 < threshold` in the same order.
  */
object Q3Analysis extends Analysis[AnalysisResult.TwoConditionsResult]:

  /** Top percentage of restaurants retained before applying the second condition. */
  val TopPercent: Double = 20.0

  /** Section name for Q3. */
  override val name: String = "Q3"

  private val perRestaurantStats: Query[FoodOrder, TwoConditionEntry] =
    Query { orders =>
      orders.groupBy(_.restaurantName).toSeq.flatMap { case (restaurant, group) =>
        for
          avgCost <- CollectionHelpers.mean(group.map(_.costOfOrder))
          avgDelivery <- CollectionHelpers.mean(group.map(_.deliveryTime))
        yield TwoConditionEntry(restaurant, avgCost, avgDelivery)
      }
    }

  private val topPercentByCost: Query[TwoConditionEntry, TwoConditionEntry] =
    Query { entries =>
      val k = math.ceil(TopPercent / 100.0 * entries.size).toInt
      CollectionHelpers.topN(entries, k)(entry => (-CollectionHelpers.round2(entry.attr1), entry.name))
    }

  private val applyConditions: Query[TwoConditionEntry, TwoConditionEntry] =
    Query { allEntities =>
      val thresholdOpt = CollectionHelpers.mean(allEntities.map(_.attr2))
      val filterPipeline = topPercentByCost.filter(entry => thresholdOpt.exists(threshold => entry.attr2 < threshold))
      filterPipeline(allEntities)
    }

  /** Composed query executing Q3 end-to-end. */
  val query: Query[FoodOrder, TwoConditionEntry] =
    perRestaurantStats.andThen(applyConditions)

  /** Runs Q3 over the given food orders.
    *
    * @param rows
    *   accepted food orders
    * @return
    *   restaurants in the top 20% by mean order cost whose mean delivery time is
    *   below the overall entity-level mean delivery time
    */
  override def run(rows: Seq[FoodOrder]): AnalysisResult.TwoConditionsResult =
    AnalysisResult.TwoConditionsResult(query(rows))
