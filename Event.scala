package ordercomponents

sealed trait Event {
  val title: String
  val datetime: String
  val description: String
  val schedule: String
  
  def getEventDetails: String
}

case class EventMallOpening(
  title: String,
  datetime: String,
  description: String,
  schedule: String,
  sponsors: List[String]
) extends Event {
  override def getEventDetails: String = 
    s"Открытие ТЦ, спонсоры: ${sponsors.mkString(", ")}."
}

case class EventNewYearsParty(
  title: String,
  datetime: String,
  description: String,
  schedule: String,
  year: String
) extends Event {
  override def getEventDetails: String = 
    s"Празднование наступления $year года"
}

case class EventWedding(
  title: String,
  datetime: String,
  description: String,
  schedule: String,
  brideNameGroomName: String
) extends Event {
  override def getEventDetails: String = 
    s"Свадьба $brideNameGroomName"
}

object Event {
  type EventFactory = () => Event
  
  val mallOpeningFactory: EventFactory = () => 
    EventMallOpening("", "", "", "", Nil)
  
  val newYearsPartyFactory: EventFactory = () => 
    EventNewYearsParty("", "", "", "", "")
  
  val weddingFactory: EventFactory = () => 
    EventWedding("", "", "", "", "")
  
  def createEvent(eventType: Int): Option[Event] = eventType match {
    case 1 => Some(mallOpeningFactory())
    case 2 => Some(newYearsPartyFactory())
    case 3 => Some(weddingFactory())
    case _ => None
  }
  
  def updateEventDetails(event: Event, details: String): Event = event match {
    case e: EventMallOpening => e.copy(sponsors = e.sponsors :+ details)
    case e: EventNewYearsParty => e.copy(year = details)
    case e: EventWedding => e.copy(brideNameGroomName = details)
  }
  
  def updateEventFields(
    event: Event,
    title: String,
    datetime: String,
    description: String,
    schedule: String
  ): Event = event match {
    case e: EventMallOpening => e.copy(title = title, datetime = datetime, description = description, schedule = schedule)
    case e: EventNewYearsParty => e.copy(title = title, datetime = datetime, description = description, schedule = schedule)
    case e: EventWedding => e.copy(title = title, datetime = datetime, description = description, schedule = schedule)
  }
}

