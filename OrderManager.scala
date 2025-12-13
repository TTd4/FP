package ordercomponents

import scala.collection.mutable
import scala.concurrent.{Future, Promise}
import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.util.{Random, Success, Failure}
import scala.io.StdIn
import scala.concurrent.ExecutionContext.Implicits.global
import scala.collection.immutable.LazyList
import java.util.concurrent.TimeUnit

class OrderManager private (numberOfWorkers: Int) {
  private val orders: mutable.Map[Int, Order] = mutable.Map.empty
  private val orderQueue: mutable.Queue[Order] = mutable.Queue.empty
  private val queueLock = new AnyRef
  private var nextId: Int = 0
  private val idLock = new AnyRef
  private val runningPromise: Promise[Boolean] = Promise.successful(true)
  
  // Запускаем обработчики заказов через Future
  private val workers: LazyList[Future[Unit]] = 
    LazyList.from(1 to numberOfWorkers).map(i => 
      processOrdersRecursive(s"Обработчик-$i")
    )
  
  // Функциональный рекурсивный обработчик заказов
  private def processOrdersRecursive(handlerName: String): Future[Unit] = {
    def processNext(): Future[Unit] = {
      val orderOpt = queueLock.synchronized {
        if (orderQueue.nonEmpty) Some(orderQueue.dequeue())
        else None
      }
      
      orderOpt match {
        case Some(order) =>
          processOrder(handlerName, order).flatMap(_ => processNext())
        case None =>
          delayFuture(100.millis).flatMap(_ => processNext())
      }
    }
    
    processNext()
  }
  
  // Обработка одного заказа через Future
  private def processOrder(handlerName: String, order: Order): Future[Unit] = {
    val startTime = System.currentTimeMillis()
    println(s"[НАЧАЛО] $handlerName начинает обработку заказа #${order.id} (${order.event.title})")
    
    val processingTime = (1000 + Random.nextInt(2000)).millis
    
    delayFuture(processingTime)
      .map(_ => {
        val (updatedOrder, shouldNotify) = order.changeStatus(InProcessing)
        updateOrder(updatedOrder)
        
        if (shouldNotify) StatusListener.notify(order.id)
        
        val endTime = System.currentTimeMillis()
        val duration = endTime - startTime
        println(s"[ОКОНЧАНИЕ] $handlerName завершил обработку заказа #${order.id} за ${duration}мс")
      })
  }
  
  // Функциональная задержка через Future
  private def delayFuture(duration: FiniteDuration): Future[Unit] = {
    val promise = Promise[Unit]()
    val scheduler = new java.util.Timer()
    scheduler.schedule(
      new java.util.TimerTask {
        def run(): Unit = {
          promise.success(())
          scheduler.cancel()
        }
      },
      duration.toMillis
    )
    promise.future
  }
  
  // Добавление заказа через Future
  def addOrder(orderData: Array[String]): Future[Option[Order]] = Future {
    Option(orderData)
      //.filter(_.length >= 6)
      .flatMap(data => 
        data(0).toIntOption
          .flatMap(Event.createEvent)
          .map(event => {
            val id = idLock.synchronized {
              val currentId = nextId
              nextId += 1
              currentId
            }
            
            val updatedEvent = Event.updateEventFields(
              event,
              data(1),
              data(2),
              data(3),
              data(4)
            )
            
            val eventWithDetails = Event.updateEventDetails(updatedEvent, data(5))
            
            Order(
              id = id,
              status = Postponed,
              event = eventWithDetails,
              resources = Nil,
              staff = Nil
            )
          })
      )
      .map { order =>
        queueLock.synchronized {
          orderQueue.enqueue(order)
          orders.put(order.id, order)
          println(s"Заказ #${order.id} добавлен в очередь на обработку. " +
                  s"Текущий статус: ${OrderStatus.toInt(order.status)}. " +
                  s"Ожидающих заказов: ${orderQueue.size}")
        }
        order
      }
  }
  
  // Добавление заказов из LazyList
  def addOrdersFromLazyList(orders: LazyList[Array[String]]): Future[List[Order]] = {
    val futures = orders.map(addOrder)
    Future.sequence(futures).map { results =>
      results.flatten.toList
    }
  }
  
  // Добавление заказа с клавиатуры через LazyList
  def addOrderFromKeyboard(): Future[Option[Order]] = {
    val orderDataLazy = InputReader.readOrderDataLazyList
    
    Future {
      val orderData = orderDataLazy.take(5).toList
      
      if (orderData.length < 5) {
        println("Недостаточно данных для создания заказа")
        None
      } else {
        val eventType = orderData(0).toIntOption.getOrElse(1)
        val details = InputReader.readEventDetailsLazyList(eventType).head
        Some(Array(
          orderData(0), // eventType
          orderData(1), // title
          orderData(2), // datetime
          orderData(3), // description
          orderData(4), // schedule
          details       // event details
        ))
      }
    }.flatMap {
      case Some(orderDataArray) => addOrder(orderDataArray)
      case None => Future.successful(None)
    }
  }
  
  def addStaff(orderId: Int): Future[Option[Staff]] = 
    Future {
      getOrder(orderId)
    }.flatMap {
      case Some(order) =>
        Future {
          println("Укажите тип персонала:\n1 - Ведущий\n2 - Фотограф")
          InputReader.readIntWithValidationLazyList(1, 2).head
        }.flatMap { staffType =>
          Staff.createStaff(staffType) match {
            case Some(staff) =>
              Future {
                val updatedStaff = Staff.readStaffFromInput(staff)
                val updatedOrder = order.addStaff(updatedStaff)
                updateOrder(updatedOrder)
                println(s"Сотрудник ${updatedStaff.name} успешно добавлен!")
                Some(updatedStaff)
              }
            case None =>
              Future {
                println("Ошибка: неверный тип персонала")
                None
              }
          }
        }
      case None =>
        Future {
          println(s"Заказ с id $orderId не найден")
          None
        }
    }
  
  def addResource(orderId: Int): Future[Option[Resource]] =
    Future {
      getOrder(orderId)
    }.flatMap {
      case Some(order) =>
        Future {
          val resource = Resource.readResourceFromInput(Resource.createVenue())
          val updatedOrder = order.addResource(resource)
          updateOrder(updatedOrder)
          println(s"Ресурс '${resource.title}' успешно добавлен!")
          Some(resource)
        }
      case None =>
        Future {
          println(s"Заказ с id $orderId не найден")
          None
        }
    }
  
  def changeStatus(orderId: Int): Future[Option[OrderStatus]] =
    Future {
      getOrder(orderId)
    }.flatMap {
      case Some(order) =>
        Future {
          println("Укажите новый статус заказа:\n0 - отменен\n1 - в обработке\n2 - отложен")
          InputReader.readIntWithValidationLazyList(0, 2).head
        }.flatMap { statusInt =>
          OrderStatus.fromInt(statusInt) match {
            case Some(newStatus) =>
              Future {
                val (updatedOrder, shouldNotify) = order.changeStatus(newStatus)
                updateOrder(updatedOrder)
                if (shouldNotify) StatusListener.notify(orderId)
                Some(newStatus)
              }
            case None =>
              Future {
                println("Неверный статус")
                None
              }
          }
        }
      case None =>
        Future {
          println(s"Заказ с id $orderId не найден")
          None
        }
    }
  
  def changeSchedule(orderId: Int): Future[Option[String]] =
    Future {
      getOrder(orderId)
    }.flatMap {
      case Some(order) =>
        Future {
          println("Укажите новое расписание: ")
          val newSchedule = InputReader.readStringLazyList.head
          val updatedOrder = order.updateSchedule(newSchedule)
          updateOrder(updatedOrder)
          Some(newSchedule)
        }
      case None =>
        Future {
          println(s"Заказ с id $orderId не найден")
          None
        }
    }
  
  def toJson(orderId: Int): Future[Option[String]] =
    Future {
      getOrder(orderId)
    }.map {
      case Some(order) =>
        val json = JsonParser.toJson(order)
        println(json)
        Some(json)
      case None =>
        println(s"Заказ с id $orderId не найден")
        None
    }
  
  def estimatePrice(orderId: Int): Future[Option[Int]] =
    Future {
      getOrder(orderId).map(PriceEstimator.estimatePrice)
    }
  
  def print(orderId: Int): Future[Unit] =
    Future {
      getOrder(orderId).fold(
        println(s"Заказ с id $orderId не найден.")
      ) { order =>
        val eventInfo = 
          s"""Мероприятие: ${order.event.title}
             |ID: ${order.id}
             |Описание: ${order.event.description}
             |Дата/время: ${order.event.datetime}
             |Расписание: ${order.event.schedule}
             |
             |${order.event.getEventDetails}
             |
             |""".stripMargin
        
        val resourcesInfo = 
          if (order.resources.nonEmpty)
            order.resources.map(resource =>
              s"- ${resource.title}\n  Описание: ${resource.description}\n  Цена: ${resource.price}\n  ${resource.getResourceDetails}"
            ).mkString("Ресурсы:\n", "\n", "\n\n")
          else
            "Ресурсы:\n  Ресурсы не добавлены\n\n"
        
        val staffInfo = 
          if (order.staff.nonEmpty)
            order.staff.map(staffMember =>
              s"- ${staffMember.name}\n  Описание: ${staffMember.description}\n  Цена: ${staffMember.price}\n  ${staffMember.getStaffDetails}"
            ).mkString("Персонал:\n", "\n", "\n")
          else
            "Персонал:\n  Персонал не добавлен\n"
        
        println(eventInfo + resourcesInfo + staffInfo)
      }
    }
  
  def printAll(): Future[Unit] =
    Future.sequence(
      orders.keys.toList.sorted.map(print)
    ).map(_ => ())
  
  def isInList(id: Int): Boolean =
    orders.contains(id)
  
  def shutdown(): Future[Unit] = Future {
    runningPromise.trySuccess(false)
  }
  
  private def getOrder(id: Int): Option[Order] = 
    orders.get(id)
  
  private def updateOrder(order: Order): Unit =
    orders.put(order.id, order)
  
}

object OrderManager {
  @volatile private var instance: Option[OrderManager] = None
  private val lock = new AnyRef
  
  def getInstance(numberOfWorkers: Int): OrderManager = {
    if (instance.isEmpty)
      lock.synchronized {
        if (instance.isEmpty)
          instance = Some(new OrderManager(numberOfWorkers))
      }
    instance.get
  }
}
