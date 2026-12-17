package a2.analysis

import a2.model.FoodOrder

/** Q1 analysis: Top-6 restaurants by total order cost.
  *
  * Groups accepted orders by `restaurantName`, sums `costOfOrder`, orders by
  * total descending (breaking ties at 2 decimal places by `restaurantName`
  * ascending), and assigns 1-based ranks to the top 6 restaurants.
  */
object Q1Analysis extends Analysis[AnalysisResult.TopNResult]:

  /** Number of top restaurants to retain. */
  val TopCount: Int = 6

  /** Section name for Q1. */
  override val name: String = "Q1"

  private val sumByRestaurant: Query[FoodOrder, (String, Double)] =
    Query { orders =>
      CollectionHelpers
        .groupAndAggregate(orders)(_.restaurantName)(_.map(_.costOfOrder).sum)
        .toSeq
    }

  private val topRestaurants: Query[(String, Double), (String, Double)] =
    Query { totals =>
      CollectionHelpers.topN(totals, TopCount) { case (restaurant, total) =>
        (-CollectionHelpers.round2(total), restaurant)
      }
    }

  private val assignRanks: Query[(String, Double), RankedEntry] =
    Query { ranked =>
      ranked.zipWithIndex.map { case ((restaurant, total), idx) =>
        RankedEntry(idx + 1, restaurant, total)
      }
    }

  /** Composed query executing Q1 end-to-end. */
  val query: Query[FoodOrder, RankedEntry] =
    sumByRestaurant.andThen(topRestaurants).andThen(assignRanks)

  /** Runs Q1 over the given food orders.
    *
    * @param rows
    *   accepted food orders
    * @return
    *   top-6 ranked restaurants by total order cost
    */
  override def run(rows: Seq[FoodOrder]): AnalysisResult.TopNResult =
    AnalysisResult.TopNResult(query(rows))
