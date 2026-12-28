package a2.io

import a2.model.{DayType, FoodOrder}
import java.nio.file.Path
import scala.io.Source
import scala.util.{Try, Using}

/** Aggregated outcome of loading a food-orders CSV file.
 *
 * @param orders        successfully parsed [[FoodOrder]] records
 * @param errors        parse errors collected from invalid rows
 * @param totalDataRows total non-empty data rows read (excluding header)
 */

final case class LoadResult(
                             orders: List[FoodOrder],
                             errors: List[ParseError],
                             totalDataRows: Int
                           )

/** Loads and validates food-order records from a UTF-8 CSV file. */
object FoodOrderLoader:
  private val ExpectedColumns = 9
  
  /** Reads the CSV at `path`, skips the header and blank lines, rejects duplicate
   * rows, and collects valid orders alongside parse errors.
   *
   * @param path filesystem path to the input CSV file
   * @return `Success(result)` with loaded orders and errors, or `Failure` if reading fails
   */
  def load(path: Path): Try[LoadResult] =
    Using(Source.fromFile(path.toFile, "UTF-8")) { source =>
      val lines = source.getLines().zipWithIndex.toList
      val dataLines = lines.drop(1).filterNot { case (line, _) => line.trim.isEmpty }

      // added duplicate row rejection
      val (ordersRev, errorsRev, _) =
        dataLines.foldLeft((List.empty[FoodOrder], List.empty[ParseError], Map.empty[String, Int])) {
          case ((orders, errors, seen), (line, idx)) =>
            val lineNum = idx + 1
            seen.get(line) match
              case Some(origLine) =>
                (orders, ParseError.DuplicateRow(lineNum, origLine, line) :: errors, seen)
              case None =>
                parseRow(line, lineNum) match
                  case Left(err) =>
                    (orders, err :: errors, seen)
                  case Right(order) =>
                    (order :: orders, errors, seen.updated(line, lineNum))
        }

      LoadResult(ordersRev.reverse, errorsRev.reverse, dataLines.size)
    }

  /** Parses and validates a single CSV data row into a [[FoodOrder]].
   *
   * @param line       raw CSV line text
   * @param lineNumber 1-based line number from the source file (used in error reporting)
   * @return `Right(order)` if valid, or `Left(error)` for the first validation failure
   */
  def parseRow(line: String, lineNumber: Int): Either[ParseError, FoodOrder] =
    val cols = splitCsvLine(line)
    if cols.length != ExpectedColumns then
      Left(ParseError.WrongColumnCount(lineNumber, ExpectedColumns, cols.length, line))
    else
      for
        orderId      <- parsePositiveInt(cols(0), "order_id", lineNumber)
        customerId   <- parsePositiveInt(cols(1), "customer_id", lineNumber)
        restaurant   <- parseNonEmpty(cols(2), "restaurant_name", lineNumber, line)
        cuisine      <- parseNonEmpty(cols(3), "cuisine_type", lineNumber, line)
        cost         <- parsePositiveDouble(cols(4), "cost_of_the_order", lineNumber)
        dayType      <- parseDayType(cols(5), lineNumber)
        rating       <- parseRating(cols(6), lineNumber)
        prepTime     <- parseNonNegativeInt(cols(7), "food_preparation_time", lineNumber)
        deliveryTime <- parseNonNegativeInt(cols(8), "delivery_time", lineNumber)
      yield FoodOrder(
        orderId, customerId, restaurant, cuisine,
        cost, dayType, rating, prepTime, deliveryTime
      )

  private def parseNonEmpty(raw: String, col: String, lineNum: Int, fullLine: String): Either[ParseError, String] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Left(ParseError.MissingField(lineNum, col, fullLine))
    else Right(trimmed)

  private def parsePositiveInt(raw: String, col: String, lineNum: Int): Either[ParseError, Int] =
    val trimmed = raw.trim
    trimmed.toIntOption match
      case None              => Left(ParseError.InvalidInt(lineNum, col, trimmed))
      case Some(n) if n <= 0 => Left(ParseError.OutOfRange(lineNum, col, trimmed, "must be > 0"))
      case Some(n)           => Right(n)

  private def parseNonNegativeInt(raw: String, col: String, lineNum: Int): Either[ParseError, Int] =
    val trimmed = raw.trim
    trimmed.toIntOption match
      case None             => Left(ParseError.InvalidInt(lineNum, col, trimmed))
      case Some(n) if n < 0 => Left(ParseError.OutOfRange(lineNum, col, trimmed, "must be >= 0"))
      case Some(n)          => Right(n)

  private def parsePositiveDouble(raw: String, col: String, lineNum: Int): Either[ParseError, Double] =
    val trimmed = raw.trim
    trimmed.toDoubleOption match
      case None                             => Left(ParseError.InvalidDouble(lineNum, col, trimmed))
      // added finite check for numbers
      case Some(d) if !d.isFinite || d <= 0 => Left(ParseError.OutOfRange(lineNum, col, trimmed, "must be finite and > 0"))
      case Some(d)                          => Right(d)

  private def parseDayType(raw: String, lineNum: Int): Either[ParseError, DayType] =
    raw.trim.toLowerCase match
      case "weekday" => Right(DayType.Weekday)
      case "weekend" => Right(DayType.Weekend)
      case other     => Left(ParseError.InvalidDayType(lineNum, other))

  private def parseRating(raw: String, lineNum: Int): Either[ParseError, Option[Int]] =
    val trimmed = raw.trim
    if trimmed.equalsIgnoreCase("Not given") then Right(None)
    else
      trimmed.toIntOption match
        case Some(r) if r >= 1 && r <= 5 => Right(Some(r))
        case _                           => Left(ParseError.InvalidRating(lineNum, trimmed))

  // Quote-aware CSV splitter (handles commas inside "..." and escaped "" quotes)
  private def splitCsvLine(line: String): List[String] =
    val fields = List.newBuilder[String]
    val current = new StringBuilder
    var inQuotes = false
    var i = 0
    while i < line.length do
      val c = line.charAt(i)
      if c == '"' then
        if inQuotes && i + 1 < line.length && line.charAt(i + 1) == '"' then
          current.append('"')
          i += 1
        else
          inQuotes = !inQuotes
      else if c == ',' && !inQuotes then
        fields += current.result()
        current.clear()
      else
        current.append(c)
      i += 1
    fields += current.result()
    fields.result()
