package ordercomponents

type PricingStrategy = Int => Int

object PricingStrategy {
  val mallOpeningStrategy: PricingStrategy = base => base * 2
  val newYearsPartyStrategy: PricingStrategy = base => (base * 0.75).toInt
  val weddingStrategy: PricingStrategy = base => base
  
  def getStrategyForEvent(event: Event): PricingStrategy = event match {
    case _: EventMallOpening => mallOpeningStrategy
    case _: EventNewYearsParty => newYearsPartyStrategy
    case _: EventWedding => weddingStrategy
  }
}

