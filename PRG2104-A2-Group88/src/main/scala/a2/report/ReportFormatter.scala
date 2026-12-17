package a2.report

import a2.analysis.{AnalysisResult, CollectionHelpers}
import java.util.Locale

/** Pure text formatter converting structured [[a2.analysis.AnalysisResult]]
  * values into the required pipe-delimited report lines.
  */
object ReportFormatter:

  /** Formats a numeric value to 2 decimal places using US locale and half-up
    * rounding.
    *
    * @param value
    *   numeric value to format
    * @return
    *   string formatted with 2 decimal places (e.g., `"14.12"`)
    */
  def formatDecimal(value: Double): String =
    String.format(Locale.US, "%.2f", CollectionHelpers.round2(value))

  /** Formats an [[AnalysisResult]] into newline-separated report lines.
    *
    * @param result
    *   pure data result produced by an analysis
    * @return
    *   formatted report body (empty string if there are no entries)
    */
  def format(result: AnalysisResult): String =
    result match
      case AnalysisResult.TopNResult(entries) =>
        entries
          .map(e => s"${e.rank}|${e.name}|${formatDecimal(e.value)}")
          .mkString("\n")

      case AnalysisResult.GroupAggregateResult(entries) =>
        entries
          .map(e => s"${e.key}|${formatDecimal(e.value)}")
          .mkString("\n")

      case AnalysisResult.TwoConditionsResult(entries) =>
        entries
          .map(e => s"${e.name}|${formatDecimal(e.attr1)}|${formatDecimal(e.attr2)}")
          .mkString("\n")

      case AnalysisResult.PeriodChangeResult(entries) =>
        entries
          .map { e =>
            val renderedChange = e.changePercent.fold("n/a")(formatDecimal)
            s"${e.period}|$renderedChange"
          }
          .mkString("\n")
