package a2

import a2.io.{DataQualityReport, FoodOrderLoader}
import java.nio.file.Path
import scala.util.{Failure, Success}

/** Entry point: `sbt "run <file>"`; with no argument reads data/dataset.csv.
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

  // TODO: load with io, report data quality, run the Analysis instances from analysis, format with report
  println("== DATA QUALITY ==")
  println("== Q1 ==")
  // TODO: Run the analysis
  println("== Q2 ==")
  // TODO: Run the analysis
  println("== Q3 ==")
  // TODO: Run the analysis
  println("== Q4 ==")
  // TODO: Run the analysis
