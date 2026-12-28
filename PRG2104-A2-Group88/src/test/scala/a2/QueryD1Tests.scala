package a2

import a2.analysis.{Q1Analysis, Q2Analysis, Query}
import a2.model.{DayType, FoodOrder}

/** Unit tests for the D1 composable [[Query]] combinators. */
class QueryD1Tests extends munit.FunSuite:

  // Helper function so that I don't have to keep typing all FoodOrder fields for every test row
  private def makeOrder(
                         id: Int,
                         restaurant: String,
                         cuisine: String,
                         cost: Double,
                         deliveryTime: Int = 20
                       ): FoodOrder =
    FoodOrder(
      orderId = id,
      customerId = 100 + id,
      restaurantName = restaurant,
      cuisineType = cuisine,
      costOfOrder = cost,
      dayOfWeek = DayType.Weekday,
      rating = Some(4),
      foodPrepTime = 15,
      deliveryTime = deliveryTime
    )

  test("Query.identity returns the input sequence unchanged") {
    val rows = Seq(
      makeOrder(1, "Alpha", "American", 20.0),
      makeOrder(2, "Beta", "Thai", 15.0)
    )

    val q = Query.identity[FoodOrder]
    assertEquals(q(rows), rows)
  }

  test("Query filter and map keep matching orders and grab restaurant names") {
    val rows = Seq(
      makeOrder(1, "CheapPlace", "Pizza", 10.0),
      makeOrder(2, "MidPlace", "Thai", 25.0),
      makeOrder(3, "FancyPlace", "French", 45.0)
    )

    // Only keep orders over 20.0, then pull out just the restaurant name
    val q = Query.identity[FoodOrder]
      .filter(_.costOfOrder > 20.0)
      .map(_.restaurantName)

    assertEquals(q(rows), Seq("MidPlace", "FancyPlace"))
  }

  test("Query.andThen chains sortBy, filter, and map in order") {
    val rows = Seq(
      makeOrder(1, "SlowEats", "Thai", 30.0, deliveryTime = 40),
      makeOrder(2, "FastEats", "Pizza", 18.0, deliveryTime = 12),
      makeOrder(3, "QuickBite", "American", 22.0, deliveryTime = 18)
    )

    // Sort fastest to slowest, keep <= 25 min, then return the restaurant names
    val pipeline = Query.sortBy[FoodOrder, Int](_.deliveryTime)
      .andThen(Query.identity[FoodOrder].filter(_.deliveryTime <= 25))
      .andThen(Query.identity[FoodOrder].map(_.restaurantName))

    assertEquals(pipeline(rows), Seq("FastEats", "QuickBite"))
  }

  test("Query combinators return empty sequence on empty input") {
    val pipeline = Query.identity[FoodOrder]
      .filter(_.costOfOrder > 10.0)
      .map(_.restaurantName)

    assertEquals(pipeline(Seq.empty), Seq.empty)
  }

  test("Q1 and Q2 composed Query pipelines produce expected results") {
    val rows = Seq(
      makeOrder(1, "Alpha", "Thai", 30.0),
      makeOrder(2, "Alpha", "Thai", 20.0),
      makeOrder(3, "Beta", "American", 40.0)
    )

    // Q1: Alpha total = 50.0, Beta total = 40.0
    val q1 = Q1Analysis.query(rows)
    assertEquals(q1.head.name, "Alpha")
    assertEqualsDouble(q1.head.value, 50.0, 1e-6)

    // Q2: American median = 40.0, Thai median = (20 + 30) / 2 = 25.0
    val q2 = Q2Analysis.query(rows)
    assertEquals(q2.map(_.key), Seq("American", "Thai"))
    assertEqualsDouble(q2(1).value, 25.0, 1e-6)
  }