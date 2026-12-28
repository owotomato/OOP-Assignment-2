package a2.io

object DataQualityReport:
  def format(result: LoadResult, maxSampleErrors: Int = 10): String =
    val readCount = result.totalDataRows
    val acceptedCount = result.orders.size
    val rejectedCount = result.errors.size

    // added the 3 pipe delimited lines that were missing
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