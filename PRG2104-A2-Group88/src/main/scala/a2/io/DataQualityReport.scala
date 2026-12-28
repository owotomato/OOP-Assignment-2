package a2.io

/** Formats readable summaries of CSV loading alongside validation results */
object DataQualityReport:

  /** Builds a plain-text quality report summarizing valid rows, unrated orders, and error breakdowns.
   *
   * @param result          loaded records and parse errors from [[FoodOrderLoader.load]]
   * @param maxSampleErrors maximum number of individual error messages to display
   * @return formatted multi-line report string
   */
  def format(result: LoadResult, maxSampleErrors: Int = 10): String =
    val readCount = result.totalDataRows
    val acceptedCount = result.orders.size
    val rejectedCount = result.errors.size


    val baseLines = List(
      s"read|$readCount",
      s"accepted|$acceptedCount",
      s"rejected|$rejectedCount"
    )

    val byCategory = result.errors
      .groupBy(_.category)
      .toList
      .sortBy { case (cat, errs) => (-errs.size, cat) }
      .map { case (cat, errs) => s"$cat|${errs.size}" }

    (baseLines ++ byCategory).mkString("\n")
