package ordercomponents

import io.circe.generic.auto._
import io.circe.syntax._
import io.circe.Encoder

object JsonParser {
  implicit val eventEncoder: Encoder[Event] = Encoder.instance {
    case e: EventMallOpening => e.asJson
    case e: EventNewYearsParty => e.asJson
    case e: EventWedding => e.asJson
  }
  
  implicit val staffEncoder: Encoder[Staff] = Encoder.instance {
    case s: StaffHost => s.asJson
    case s: StaffPhotographer => s.asJson
  }
  
  implicit val resourceEncoder: Encoder[Resource] = Encoder.instance {
    case r: ResourceVenue => r.asJson
  }
  
  implicit val orderStatusEncoder: Encoder[OrderStatus] = Encoder.encodeInt.contramap(OrderStatus.toInt)
  
  implicit val orderEncoder: Encoder[Order] = Encoder.instance { order =>
    Map(
      "id" -> order.id.asJson,
      "status" -> order.status.asJson,
      "event" -> order.event.asJson,
      "resources" -> order.resources.asJson,
      "staff" -> order.staff.asJson
    ).asJson
  }
  
  def toJson(order: Order): String = {
    order.asJson.spaces2
  }
}

