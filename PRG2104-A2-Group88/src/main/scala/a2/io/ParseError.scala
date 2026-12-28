package a2.io

/**This indicates a formatting or validation error that occurred during the parsing of a CSV row. */
enum ParseError:
  case WrongColumnCount(line: Int, expected: Int, actual: Int, raw: String)
  case MissingField(line: Int, column: String, raw: String)
  case InvalidInt(line: Int, column: String, value: String)
  case InvalidDouble(line: Int, column: String, value: String)
  case InvalidDayType(line: Int, value: String)
  case InvalidRating(line: Int, value: String)
  case OutOfRange(line: Int, column: String, value: String, reason: String)
  case DuplicateRow(line: Int, originalLine: Int, raw: String)

  /** Returns 1-based CSV line number where the error occured */
  def lineNumber: Int = this match
    case WrongColumnCount(l, _, _, _) => l
    case MissingField(l, _, _)         => l
    case InvalidInt(l, _, _)           => l
    case InvalidDouble(l, _, _)        => l
    case InvalidDayType(l, _)          => l
    case InvalidRating(l, _)           => l
    case OutOfRange(l, _, _, _)        => l
    case DuplicateRow(l, _, _)         => l

  /** Returns short category label used in grouping the errors in the reports */
  def category: String = this match
    case _: WrongColumnCount => "WrongColumnCount"
    case _: MissingField     => "MissingField"
    case _: InvalidInt       => "InvalidInt"
    case _: InvalidDouble    => "InvalidDouble"
    case _: InvalidDayType   => "InvalidDayType"
    case _: InvalidRating    => "InvalidRating"
    case _: OutOfRange       => "OutOfRange"
    case _: DuplicateRow     => "DuplicateRow"

  /** Returns a readable description of the parsing error. */
  def message: String = this match
    case WrongColumnCount(l, exp, act, _) => s"Line $l: expected $exp columns, found $act"
    case MissingField(l, col, _)          => s"Line $l: missing required field '$col'"
    case InvalidInt(l, col, v)            => s"Line $l: invalid integer '$v' in '$col'"
    case InvalidDouble(l, col, v)         => s"Line $l: invalid decimal '$v' in '$col'"
    case InvalidDayType(l, v)             => s"Line $l: invalid day_of_the_week '$v' (expected Weekday or Weekend)"
    case InvalidRating(l, v)              => s"Line $l: invalid rating '$v' (expected 1..5 or 'Not given')"
    case OutOfRange(l, col, v, reason)    => s"Line $l: '$col' value '$v' out of range ($reason)"
    case DuplicateRow(l, orig, _)         => s"Line $l: duplicate row (first seen on line $orig)"
