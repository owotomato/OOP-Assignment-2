package a2.io

import a2.model.{DayType, FoodOrder}
import java.nio.file.Path
import scala.io.Source
import scala.util.{Try, Using}

final case class LoadResult(
                             orders: List[FoodOrder],
                             errors: List[ParseError],
                             totalDataRows: Int
                           )

object FoodOrderLoader:
  private val ExpectedColumns = 9

  def load(path: Path): Try[LoadResult] =
    Using(Source.fromFile(path.toFile, "UTF-8")) { source =>
      val lines = source.getLines().zipWithIndex.toList
      val dataLines = lines.drop(1).filterNot { case (line, _) => line.trim.isEmpty }

      val parsed = dataLines.map { case (line, idx) =>
        parseRow(line, lineNumber = idx + 1)
      }

      val errors = parsed.collect { case Left(err) => err }
      val orders = parsed.collect { case Right(order) => order }

      LoadResult(orders, errors, dataLines.size)
    }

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
      case None                   => Left(ParseError.InvalidInt(lineNum, col, trimmed))
      case Some(n) if n <= 0      => Left(ParseError.OutOfRange(lineNum, col, trimmed, "must be > 0"))
      case Some(n)                => Right(n)

  private def parseNonNegativeInt(raw: String, col: String, lineNum: Int): Either[ParseError, Int] =
    val trimmed = raw.trim
    trimmed.toIntOption match
      case None                   => Left(ParseError.InvalidInt(lineNum, col, trimmed))
      case Some(n) if n < 0       => Left(ParseError.OutOfRange(lineNum, col, trimmed, "must be >= 0"))
      case Some(n)                => Right(n)

  private def parsePositiveDouble(raw: String, col: String, lineNum: Int): Either[ParseError, Double] =
    val trimmed = raw.trim
    trimmed.toDoubleOption match
      case None                   => Left(ParseError.InvalidDouble(lineNum, col, trimmed))
      case Some(d) if d <= 0.0    => Left(ParseError.OutOfRange(lineNum, col, trimmed, "must be > 0"))
      case Some(d)                => Right(d)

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