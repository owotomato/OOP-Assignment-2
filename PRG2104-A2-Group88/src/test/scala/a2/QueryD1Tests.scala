package a2

import a2.analysis.Query
import a2.model.{DayType, FoodOrder}

//Unit tests for the Query combinators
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