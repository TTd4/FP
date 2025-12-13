package ordercomponents

sealed trait OrderStatus
case object Cancelled extends OrderStatus
case object InProcessing extends OrderStatus
case object Postponed extends OrderStatus

object OrderStatus {
  def fromInt(status: Int): Option[OrderStatus] = status match {
    case 0 => Some(Cancelled)
    case 1 => Some(InProcessing)
    case 2 => Some(Postponed)
    case _ => None
  }
  
  def toInt(status: OrderStatus): Int = status match {
    case Cancelled => 0
    case InProcessing => 1
    case Postponed => 2
  }
}

case class Order(
  id: Int,
  status: OrderStatus,
  event: Event,
  resources: List[Resource],
  staff: List[Staff]
) {
  def changeStatus(newStatus: OrderStatus): (Order, Boolean) = {
    val shouldNotify = newStatus == Cancelled && status != Cancelled
    (this.copy(status = newStatus), shouldNotify)
  }
  
  def addResource(resource: Resource): Order = 
    this.copy(resources = resources :+ resource)
  
  def addStaff(staffMember: Staff): Order = 
    this.copy(staff = staff :+ staffMember)
  
  def updateSchedule(newSchedule: String): Order = {
    val updatedEvent = event match {
      case e: EventMallOpening => e.copy(schedule = newSchedule)
      case e: EventNewYearsParty => e.copy(schedule = newSchedule)
      case e: EventWedding => e.copy(schedule = newSchedule)
    }
    this.copy(event = updatedEvent)
  }
}

