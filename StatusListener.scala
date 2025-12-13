package ordercomponents

object StatusListener {
  def notify(id: Int): Unit = {
    println(s"Заказ $id отменен!")
  }
}

