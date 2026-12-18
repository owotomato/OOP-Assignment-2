package a2

import a2.analysis.*
import a2.model.{DayType, FoodOrder}


//Unit tests for Q1–Q4
class AnalysisTests extends munit.FunSuite:

  
  // Helper function so that I don't have to keep typing all FoodOrder fields for every test row
  private def makeOrder(
                         id: Int,
                         restaurant: String,
                         cuisine: String,
                         cost: Double,
                         day: DayType = DayType.Weekday,
                         deliveryTime: Int = 20
                       ): FoodOrder =
  
    FoodOrder(
      orderId = id,
      customerId = 100 + id,
      restaurantName = restaurant,
      cuisineType = cuisine,
      costOfOrder = cost,
      dayOfWeek = day,
      rating = Some(4),
      foodPrepTime = 15,
      deliveryTime = deliveryTime
    )

  
  
  test("Q1 sums cost per restaurant, breaks ties alphabetically, and only keeps the top 6") {
    val rows = Seq(
      makeOrder(1, "Zebra Cafe", "American", 50.0),
      makeOrder(2, "Alpha Diner", "American", 20.0),
      makeOrder(3, "Alpha Diner", "American", 30.0), // Alpha Diner total = 50.0 (ties Zebra, comes first)
      makeOrder(4, "Beta Bistro", "French", 40.0),
      makeOrder(5, "Gamma Grill", "Greek", 35.0),
      makeOrder(6, "Delta Deli", "Italian", 30.0),
      makeOrder(7, "Epsilon Eats", "Thai", 25.0),
      makeOrder(8, "Omega Oven", "Pizza", 10.0)     // 7th place, should be dropped
    )

    
    // Expected order: Alpha (50), Zebra (50), Beta (40), Gamma (35), Delta (30), Epsilon (25)
    val result = Q1Analysis.run(rows)

    assertEquals(result.entries.size, 6)
    assertEquals(result.entries.head, RankedEntry(1, "Alpha Diner", 50.0))
    assertEquals(result.entries(1), RankedEntry(2, "Zebra Cafe", 50.0))
    assertEquals(result.entries.last, RankedEntry(6, "Epsilon Eats", 25.0))
  }

  
  test("Q2 handles odd and even medians and sorts cuisines alphabetically") {
    val rows = Seq(
      makeOrder(1, "R1", "Thai", 30.0),
      makeOrder(2, "R2", "Thai", 10.0),
      makeOrder(3, "R3", "Thai", 20.0),              // (10, 20, 30) Therefore, median is 20
      makeOrder(4, "R4", "American", 40.0),
      makeOrder(5, "R5", "American", 10.0),
      makeOrder(6, "R6", "American", 30.0),
      makeOrder(7, "R7", "American", 20.0)           // (10, 20, 30, 40) Median = (20 + 30) / 2 = 25
    )

    val result = Q2Analysis.run(rows)

    assertEquals(result.entries.size, 2)
    assertEquals(result.entries(0), GroupAggregateEntry("American", 25.0))
    assertEquals(result.entries(1), GroupAggregateEntry("Thai", 20.0))
  }

  
  
  test("Q3 keeps a top 20% restaurant if its mean delivery time is below the overall mean") {
    val rows = Seq(
      makeOrder(1, "TopPlace", "French", 100.0, deliveryTime = 10),
      makeOrder(2, "R2", "American", 20.0, deliveryTime = 30),
      makeOrder(3, "R3", "Italian", 20.0, deliveryTime = 30),
      makeOrder(4, "R4", "Thai", 20.0, deliveryTime = 30),
      makeOrder(5, "R5", "Chinese", 20.0, deliveryTime = 30)
    )

    // Top 20% of 5 restaurants = 1 restaurant
    // Average delivery time across all 5 = (10+30+30+30+30)/5 = 26 minutes. TopPlace takes 10 minutes (< 26), so keep it.
    val result = Q3Analysis.run(rows)

    
    assertEquals(result.entries.size, 1)
    assertEquals(result.entries.head, TwoConditionEntry("TopPlace", 100.0, 10.0))
  }

  
  test("Q3 drops a top 20% restaurant if its mean delivery time is not below the overall mean") {
    val rows = Seq(
      makeOrder(1, "SlowTop", "French", 100.0, deliveryTime = 40),
      makeOrder(2, "R2", "American", 20.0, deliveryTime = 20),
      makeOrder(3, "R3", "Italian", 20.0, deliveryTime = 20),
      makeOrder(4, "R4", "Thai", 20.0, deliveryTime = 20),
      makeOrder(5, "R5", "Chinese", 20.0, deliveryTime = 20)
    )

    
    // Average delivery time across all 5 = (40 + 20 + 20 + 20 + 20) / 5 = 24 min.
    // SlowTop is 40 min (slower than 24), so drop it.
    val result = Q3Analysis.run(rows)

    assertEquals(result.entries, Nil)
  }

  
  test("Q4 calculates the percentage change from Weekday to Weekend") {
    val rows = Seq(
      makeOrder(1, "R1", "Pizza", 20.0, day = DayType.Weekday),
      makeOrder(2, "R2", "Pizza", 15.0, day = DayType.Weekday), // sum = 35.0
      makeOrder(3, "R3", "Pizza", 30.0, day = DayType.Weekend),
      makeOrder(4, "R4", "Pizza", 25.0, day = DayType.Weekend)  // sum = 55.0
    )

    // Weekend total is 55, Weekday is 35 which is an increase of 20.
    // (20 / 35) * 100 = 57.14%
    val result = Q4Analysis.run(rows)

    assertEquals(result.entries.size, 1)
    assertEquals(result.entries.head.period, "Weekend")
    assertEqualsDouble(result.entries.head.changePercent.get, 57.142857, 1e-4)
  }

  
  test("Q4 returns None when the previous period total is 0") {
    val rows = Seq(
      makeOrder(1, "R1", "Pizza", 0.0, day = DayType.Weekday),
      makeOrder(2, "R2", "Pizza", 50.0, day = DayType.Weekend)
    )

    
    val result = Q4Analysis.run(rows)

    assertEquals(result.entries.size, 1)
    assertEquals(result.entries.head, PeriodChangeEntry("Weekend", None))
  }