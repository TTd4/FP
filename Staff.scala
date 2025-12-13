package ordercomponents

import scala.io.StdIn
import scala.collection.immutable.LazyList

sealed trait Staff {
  val name: String
  val description: String
  val price: Int
  
  def getStaffDetails: String
}

case class StaffHost(
  name: String,
  description: String,
  price: Int,
  experience: String
) extends Staff {
  override def getStaffDetails: String = s"Опыт: $experience"
}

case class StaffPhotographer(
  name: String,
  description: String,
  price: Int,
  portfolio: String,
  equipment: String
) extends Staff {
  override def getStaffDetails: String = 
    s"Портфолио: $portfolio, оборудование: $equipment"
}

object Staff {
  type StaffFactory = () => Staff
  
  val hostFactory: StaffFactory = () => 
    StaffHost("", "", 0, "")
  
  val photographerFactory: StaffFactory = () => 
    StaffPhotographer("", "", 0, "", "")
  
  def createStaff(staffType: Int): Option[Staff] = staffType match {
    case 1 => Some(hostFactory())
    case 2 => Some(photographerFactory())
    case _ => None
  }
  
  def readStaffFromInput(staff: Staff): Staff = {
    val inputData = InputReader.readStaffDataLazyList
    
    staff match {
      case h: StaffHost =>
        val data = inputData.take(4).toList
        h.copy(
          name = data(0),
          description = data(1),
          price = data(2).toInt,
          experience = data(3)
        )
      
      case p: StaffPhotographer =>
        val data = inputData.take(5).toList
        p.copy(
          name = data(0),
          description = data(1),
          price = data(2).toInt,
          portfolio = data(3),
          equipment = data(4)
        )
    }
  }
}

