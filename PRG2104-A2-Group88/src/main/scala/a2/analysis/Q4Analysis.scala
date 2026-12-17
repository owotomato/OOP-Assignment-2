package a2.analysis

import a2.model.FoodOrder

/** Q4 analysis: Period-over-period percentage change in total order cost across
  * day types (`Weekday` to `Weekend`).
  *
  * Groups accepted orders by `dayOfWeek` as text, sums `costOfOrder` for each
  * period, sorts periods alphabetically ascending, and computes
  * `(current - previous) / previous * 100` for each period after the first
  * (yielding `None` when `previous == 0`).
  */
object Q4Analysis extends Analysis[AnalysisResult.PeriodChangeResult]:

  /** Section name for Q4. */
  override val name: String = "Q4"

  /** Runs Q4 over the given food orders.
    *
    * @param rows
    *   accepted food orders
    * @return
    *   percentage change entries for each period after the first
    */
  override def run(rows: Seq[FoodOrder]): AnalysisResult.PeriodChangeResult =
    val totalsByPeriod =
      CollectionHelpers
        .groupAndAggregate(rows)(_.dayOfWeek.toString)(_.map(_.costOfOrder).sum)
        .toSeq
        .sortBy(_._1)

    val entries = totalsByPeriod.zip(totalsByPeriod.drop(1)).map {
      case ((_, previousTotal), (currentPeriod, currentTotal)) =>
        val changePct =
          if previousTotal == 0.0 then None
          else Some((currentTotal - previousTotal) / previousTotal * 100.0)
        PeriodChangeEntry(currentPeriod, changePct)
    }

    AnalysisResult.PeriodChangeResult(entries)
