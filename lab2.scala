import scala.concurrent.duration.Duration
import scala.concurrent.{Await, Future}
import scala.concurrent.ExecutionContext.Implicits.global

/*

### Вариант 7
Нормализация значений массива:
Параллельно посчитать минимум и максимум массива и поделить все элементы на разницу и переместить в диапозон от 0 до 1
```scala
def normalize(data:Seq[Double], threadsNumber:Int):Seq[Double]
```

 */

def normalize(data: Seq[Double], threadsNumber: Int): Seq[Double] =
  if (data.isEmpty) return Seq.empty[Double]

  def splitData[T](data: Seq[T], parts: Int): Vector[Seq[T]] =
    val blockSize = (data.size + parts - 1) / parts
    data.grouped(blockSize).toVector

  val block = splitData(data, threadsNumber)

  val minMaxFutures = block.map: block =>
    Future:
      if (block.isEmpty)
        (Double.PositiveInfinity, Double.NegativeInfinity)
      else
        (block.min, block.max)


  val minMaxResults = Await.result(Future.sequence(minMaxFutures), Duration.Inf)
  val globalMin = minMaxResults.map(_._1).min
  val globalMax = minMaxResults.map(_._2).max

  if (globalMin == globalMax)
    return data.map(_ => 0.5)

  val range = globalMax - globalMin

  val normalizedFutures = block.map: block =>
    Future:
      block.map: value =>
        (value - globalMin) / range


  val normalizedBlocks = Await.result(Future.sequence(normalizedFutures), Duration.Inf)
  normalizedBlocks.flatten


@main
def main(): Unit =
  val data = Seq(1.0, 2.0, 3.0, 4.0, 5.0, 6.0)
  println(normalize(data, 1))
