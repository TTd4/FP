package ordercomponents

object PriceEstimator {
  def estimatePrice(order: Order): Int = {
    val basePrice = 
      order.staff.map(_.price).sum + 
      order.resources.map(_.price).sum
    
    val strategy = PricingStrategy.getStrategyForEvent(order.event)
    val additionalPrice = strategy(basePrice)
    
    basePrice + additionalPrice
  }
}

