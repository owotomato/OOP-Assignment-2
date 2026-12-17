package a2

import a2.io.{FoodOrderLoader, ParseError}
import a2.model.DayType
import java.nio.file.Path

  // Handles unit tests for CSV loading and malformed row handling using good_data.csv and bad_data.csv
class LoaderSuite extends munit.FunSuite:

  test("reads all 4 valid rows from good_data.csv including the quoted commas and Not given rating"){
    val goodResult = FoodOrderLoader.load(Path.of("src/test/resources/fixtures/good_data.csv")).get
  
    // good_data.csv has 4 rows (1001-1004), all of which are valid
    assertEquals(goodResult.totalDataRows, 4)
    assertEquals(goodResult.orders.size, 4)
    assertEquals(goodResult.errors.size, 0)
  
    //First row shows "Pizza, Pasta & More". The comma stays inside the quotes and the day is a Weekday.
    assertEquals(goodResult.orders.head.restaurantName, "Pizza, Pasta & More")
    assertEquals(goodResult.orders.head.dayOfWeek, DayType.Weekday)
  
    //The third row has "Not given" as a rating which then becomes None
    assertEquals(goodResult.orders(2).rating, None)
  }
  
  test("Skips blank lines and catches the broken rows in bad_data.csv"){
    val badResult = FoodOrderLoader.load(Path.of("src/test/resources/fixtures/bad_data.csv")).get
  
    //One blank line should be skipped and 5 non blank rows should be shown
    //2001 and 2002 are fine, 2003 only has 7 columns, 2004 has a missing restaurant_name and 2005 list "free" as cost.
    assertEquals(badResult.totalDataRows, 5)
    assertEquals(badResult.orders.size, 2)
    assertEquals(badResult.errors.size, 3)
    assert(badResult.errors(0).isInstanceOf[ParseError.WrongColumnCount])
    assert(badResult.errors(1).isInstanceOf[ParseError.MissingField])
    assert(badResult.errors(2).isInstanceOf[ParseError.InvalidDouble])
    }
  
  test("rejects invalid ratings and day_of_the_week"){
    val badRatingRow = "3001, 112, YumYums, Fusion, 15, Weekday, 9, 10, 12"
    val badDayRow = "3002, 178, Burger101, American, 25, Holiday, 4, 15, 20"
  
    //Rating 9 is outside the 1 to 5 range. Results in InvalidRating
    //Holiday is not Weekday or Weekend. Results in InvalidDayType
    assert(FoodOrderLoader.parseRow(badRatingRow, 2).left.exists(_.isInstanceOf[ParseError.InvalidRating]))
    assert(FoodOrderLoader.parseRow(badDayRow, 3).left.exists(_.isInstanceOf[ParseError.InvalidDayType]))
  }