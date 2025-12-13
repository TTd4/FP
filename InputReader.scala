package ordercomponents

import scala.io.StdIn
import scala.collection.immutable.LazyList

object InputReader {
  // LazyList для чтения ввода пользователя
  def readIntLazyList: LazyList[Option[Int]] =
    LazyList.continually(readIntOption())
  
  def readStringLazyList: LazyList[String] =
    LazyList.continually(StdIn.readLine())
  
  private def readIntOption(): Option[Int] =
    try Some(StdIn.readInt())
    catch {
      case _: NumberFormatException =>
        println("Ошибка: введите целое число")
        None
    }
  
  // Валидация ввода с использованием LazyList
  def readIntWithValidationLazyList(min: Int, max: Int): LazyList[Int] = {
    def loop(): LazyList[Int] = {
      val valueOpt = readIntLazyList.head
      valueOpt match {
        case Some(value) if value >= min && value <= max => LazyList(value)
        case Some(_) =>
          println(s"Ошибка: введите число от $min до $max")
          loop()
        case None => loop()
      }
    }
    loop()
  }
  
  // Чтение данных заказа через LazyList
  def readOrderDataLazyList: LazyList[String] = {
    val prompts = LazyList(
      "Укажите тип мероприятия (1 - Открытие ТЦ, 2 - Новогодний утренник, 3 - Свадьба): ",
      "Введите название мероприятия: ",
      "Введите дату и время (формат: YYYY-MM-DD HH:MM): ",
      "Введите описание мероприятия: ",
      "Введите расписание: "
    )
    
    prompts.zipWithIndex.map { case (prompt, idx) =>
      println(prompt)
      if (idx == 0) {
        val eventType = readIntWithValidationLazyList(1, 3).head
        eventType.toString
      } else {
        readStringLazyList.head
      }
    }
  }
  
  // Чтение дополнительных деталей мероприятия через LazyList
  def readEventDetailsLazyList(eventType: Int): LazyList[String] = {
    val prompt = eventType match {
      case 1 => "Введите спонсора (можно несколько через запятую): "
      case 2 => "Введите год: "
      case 3 => "Введите имена жениха и невесты: "
      case _ => "Введите дополнительные детали: "
    }
    
    LazyList(prompt).map { p =>
      println(p)
      readStringLazyList.head
    }
  }
  
  // Чтение данных персонала через LazyList
  def readStaffDataLazyList: LazyList[String] =
    LazyList(
      "Введите имя работника: ",
      "Введите описание работника: ",
      "Введите стоимость услуг работника: ",
      "Введите опыт/портфолио: ",
      "Введите оборудование (для фотографа): "
    ).zipWithIndex.map { case (prompt, idx) =>
      println(prompt)
      if (idx == 2) {
        val price = readIntWithValidationLazyList(1, Int.MaxValue).head
        price.toString
      } else {
        StdIn.readLine()
      }
    }
  
  // Чтение данных ресурса через LazyList
  def readResourceDataLazyList: LazyList[String] =
    LazyList(
      "Введите название ресурса: ",
      "Введите описание ресурса: ",
      "Введите стоимость ресурса: ",
      "Введите особенности помещения: ",
      "Введите площадь помещения: "
    ).zipWithIndex.map { case (prompt, idx) =>
      println(prompt)
      if (idx == 2 || idx == 4) {
        val value = readIntWithValidationLazyList(1, Int.MaxValue).head
        value.toString
      } else {
        StdIn.readLine()
      }
    }
}
