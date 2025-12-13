package ordercomponents

import scala.collection.immutable.LazyList

sealed trait Resource {
  val title: String
  val description: String
  val price: Int
  
  def getResourceDetails: String
}

case class ResourceVenue(
  title: String,
  description: String,
  price: Int,
  area: Int,
  features: String
) extends Resource {
  override def getResourceDetails: String = 
    s"Площадь: $area, особенности: $features"
}

object Resource {
  def createVenue(): ResourceVenue = 
    ResourceVenue("", "", 0, 0, "")
  
  def readResourceFromInput(resource: ResourceVenue): ResourceVenue = {
    val inputData = InputReader.readResourceDataLazyList.take(5).toList
    resource.copy(
      title = inputData(0),
      description = inputData(1),
      price = inputData(2).toInt,
      features = inputData(3),
      area = inputData(4).toInt
    )
  }
}

