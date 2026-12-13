package a2.io

object DataQualityReport:
  def format(result: LoadResult, maxSampleErrors: Int = 10): String =
    val validCount = result.orders.size
    val errorCount = result.errors.size
    val validPct =
      if result.totalDataRows == 0 then 0.0
      else (validCount.toDouble / result.totalDataRows) * 100.0

    val unratedCount = result.orders.count(_.rating.isEmpty)

    val byCategory = result.errors
      .groupBy(_.category)
      .view
      .mapValues(_.size)
      .toList
      .sortBy(-_._2)

    val categoryLines =
      if byCategory.isEmpty then "  (none)"
      else byCategory.map { case (cat, count) => s"  - $cat: $count" }.mkString("\n")

    val sampleLines =
      if result.errors.isEmpty then "  (none)"
      else
        result.errors
          .take(maxSampleErrors)
          .map(e => s"  - ${e.message}")
          .mkString("\n")

    s"""=== Data Quality Report ===
       |Total data rows : ${result.totalDataRows}
       |Valid rows      : $validCount (${f"$validPct%.2f"}%)
       |Rejected rows   : $errorCount
       |Unrated orders  : $unratedCount ('Not given' -> None)
       |
       |Errors by type:
       |$categoryLines
       |
       |Sample errors (up to $maxSampleErrors):
       |$sampleLines""".stripMargin