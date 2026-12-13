package a2.model

enum DayType:
  case Weekday, Weekend

final case class FoodOrder(
  orderId: Int,
  customerId: Int,
  restaurantName: String,
  cuisineType: String,
  costOfOrder: Double,
  dayOfWeek: DayType,
  rating: Option[Int],
  foodPrepTime: Int,
  deliveryTime: Int
):
  def totalTimeMinutes: Int = foodPrepTime + deliveryTime
