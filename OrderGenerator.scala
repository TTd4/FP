package ordercomponents

import scala.util.Random
import scala.collection.immutable.LazyList

object OrderGenerator {
  private val random = new Random
  
  private val eventTypes = List(1, 2, 3) // 1 - MallOpening, 2 - NewYearsParty, 3 - Wedding
  private val titles = List(
    "Гранд открытие ТЦ 'Меридиан'",
    "Новогодняя ёлка",
    "Свадьба усадьба",
    "День Рождения",
    "Корпоратив",
    "Юбилей",
    "Выпускной",
    "Презентация"
  )
  private val descriptions = List(
    "Торжественное открытие ТЦ",
    "Детский новогодний праздник",
    "Свадьба у бобровых",
    "Отмечаем днюху в ресторане",
    "Корпоративное мероприятие",
    "Юбилейное торжество",
    "Выпускной вечер",
    "Презентация нового продукта"
  )
  private val schedules = List(
    "10:00 - сбор гостей",
    "14:00 - начало представления",
    "16:00 - начало представления",
    "11:00 - начало представления",
    "18:00 - начало мероприятия",
    "19:00 - торжественный ужин",
    "20:00 - развлекательная программа"
  )
  private val sponsors = List("arbuz", "Бизнес отца", "Спонсор 1", "Спонсор 2", "Спонсор 3")
  private val years = List("2023", "2024", "2025", "2026", "2027")
  private val brideGroomNames = List("Иван и Мария", "Петр и Анна", "Алексей и Елена", "Дмитрий и Ольга")
  
  private def formatTwoDigits(n: Int): String = f"$n%02d"
  
  def generateOrderData: Array[String] = {
    val eventType = random.shuffle(eventTypes).head
    val title = random.shuffle(titles).head
    val description = random.shuffle(descriptions).head
    val schedule = random.shuffle(schedules).head
    val datetime = s"202${random.nextInt(10)}-${formatTwoDigits(random.nextInt(12) + 1)}-${formatTwoDigits(random.nextInt(28) + 1)} ${formatTwoDigits(random.nextInt(24))}:00"
    
    val details = eventType match {
      case 1 => random.shuffle(sponsors).head
      case 2 => random.shuffle(years).head
      case 3 => random.shuffle(brideGroomNames).head
      case _ => ""
    }
    
    Array(eventType.toString, title, datetime, description, schedule, details)
  }
  
  def generateOrders: LazyList[Array[String]] =
    LazyList.continually(generateOrderData)
  
  def generateOrders(count: Int): LazyList[Array[String]] =
    LazyList.fill(count)(generateOrderData)
}

