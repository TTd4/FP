package ordercomponents

case class Action(execute: (String) => Unit)

case class MenuItem(text: String, action: Action)

case class Menu(items: Seq[MenuItem]) {
  def show: String = 
    items.zipWithIndex.map { case (item, idx) => 
      s"$idx - ${item.text}"
    }.mkString("\n")
  
  def execute(choice: Int, args: String = ""): Unit =
    if (choice >= 0 && choice < items.length) {
      items(choice).action.execute(args)
    } else {
      println("Неверный выбор")
    }
}

