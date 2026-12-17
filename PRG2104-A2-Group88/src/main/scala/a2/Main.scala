package a2

import a2.analysis.{Analysis, AnalysisResult, Q1Analysis, Q2Analysis, Q3Analysis, Q4Analysis}
import a2.io.{DataQualityReport, FoodOrderLoader}
import a2.report.ReportFormatter
import java.nio.file.Path
import scala.util.{Failure, Success}

/** Entry point: `sbt "run <file>"`; with no argument reads data/food_order.csv.
  * Print ONLY the five sections to standard output (see brief, Section 1.4). */
@main def analyse(args: String*): Unit =
  val path = args.headOption.getOrElse("data/food_order.csv")
  Console.err.println(s"Reading $path")

  FoodOrderLoader.load(Path.of(path)) match
    case Failure(ex) =>
      Console.err.println(s"Failed to load '$path': ${ex.getMessage}")
      sys.exit(1)

    case Success(result) =>
      println("== DATA QUALITY ==")
      println(DataQualityReport.format(result))

      val orders = result.orders
      val analyses: Seq[Analysis[AnalysisResult]] = Seq(
        Q1Analysis,
        Q2Analysis,
        Q3Analysis,
        Q4Analysis
      )

      analyses.foreach { analysis =>
        println(s"== ${analysis.name} ==")
        val formatted = ReportFormatter.format(analysis.run(orders))
        if formatted.nonEmpty then println(formatted)
      }
