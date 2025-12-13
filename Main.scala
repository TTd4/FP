import ordercomponents.{OrderManager, OrderGenerator, InputReader, Menu, MenuItem, Action}
import scala.collection.immutable.LazyList
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Await
import scala.concurrent.duration.Duration

@main
def main(): Unit = {
  println("Hello and welcome!")
  
  val orderManager = OrderManager.getInstance(2)
  val predefinedOrders: LazyList[Array[String]] = OrderGenerator.generateOrders(4).take(4)
  
  val menu = Menu(Seq(
    MenuItem("Вывести все заказы", Action(_ => 
      Await.result(orderManager.printAll(), Duration.Inf)
    )),
    MenuItem("Добавить новый заказ (с клавиатуры)", Action(_ => 
      Await.result(orderManager.addOrderFromKeyboard(), Duration.Inf) match {
        case Some(_) => println("Заказ успешно добавлен!")
        case None => println("Не удалось создать заказ")
      }
    )),
    MenuItem("Добавить новый заказ (из предопределенных)", Action(_ => 
      Await.result(
        orderManager.addOrdersFromLazyList(predefinedOrders),
        Duration.Inf
      )
    )),
    MenuItem("Добавить персонал к существующему заказу", Action(_ => {
      println("Введите id заказа:")
      InputReader.readIntLazyList.head.foreach { orderId =>
        Await.result(orderManager.addStaff(orderId), Duration.Inf)
      }
    })),
    MenuItem("Добавить ресурсы к существующему заказу", Action(_ => {
      println("Введите id заказа:")
      InputReader.readIntLazyList.head.foreach { orderId =>
        Await.result(orderManager.addResource(orderId), Duration.Inf)
      }
    })),
    MenuItem("Изменить статус заказа", Action(_ => {
      println("Введите id заказа:")
      InputReader.readIntLazyList.head.foreach { orderId =>
        Await.result(orderManager.changeStatus(orderId), Duration.Inf)
      }
    })),
    MenuItem("Изменить расписание", Action(_ => {
      println("Введите id заказа:")
      InputReader.readIntLazyList.head.foreach { orderId =>
        Await.result(orderManager.changeSchedule(orderId), Duration.Inf)
      }
    })),
    MenuItem("Экспорт в json", Action(_ => {
      println("Введите id заказа:")
      InputReader.readIntLazyList.head.foreach { orderId =>
        Await.result(orderManager.toJson(orderId), Duration.Inf)
      }
    })),
    MenuItem("Оценить стоимость заказа", Action(_ => {
      println("Введите id заказа:")
      InputReader.readIntLazyList.head.foreach { orderId =>
        Await.result(orderManager.estimatePrice(orderId), Duration.Inf) match {
          case Some(price) => println(s"Оценка стоимости заказа: $price")
          case None => println("Заказ не найден")
        }
      }
    })),
    MenuItem("Сгенерировать случайные заказы", Action(_ => {
      println("Сколько заказов сгенерировать?")
      InputReader.readIntLazyList.head.foreach { count =>
        val orders: LazyList[Array[String]] = OrderGenerator.generateOrders(count).take(count)
        Await.result(
          orderManager.addOrdersFromLazyList(orders),
          Duration.Inf
        )
        println(s"Сгенерировано $count заказов")
      }
    }))
  ))
  
  def menuLoop(): Unit =
    while (true) {
      println(menu.show)
      val input = InputReader.readIntLazyList.head
      input.foreach(choice => menu.execute(choice))
    }
  
  menuLoop()
}
