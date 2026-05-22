package recfun
import scala.collection.mutable.Stack

object RecFun extends RecFunInterface {

  def main(args: Array[String]): Unit = {
    println("Pascal's Triangle")
    for (row <- 0 to 10) {
      for (col <- 0 to row)
        print(s"${pascal(col, row)} ")
      println()
    }
    val input = List('{', '}', '[', '(', ')', ']')
    println("-----------------" + balance(input))
    val input2 = List('{', '}', '[', '}', '(', ')', ']')
    println("-----------------" + balance(input2))
    val input3 = List('(', ')', ')', '(')
    println("-----------------" + balance(input3))
    println("-----------------" + balance("(if (zero? x) max (/ 1 x))".toList))
    val coinList : List[Int] = List(1,2, 5, 10)

    println("countingChange(12) is " + countChange(12, coinList))

  }

  /**
   * Exercise 1
   */
  /**
   * iterate on every row
   * for 1 st row print 1
   * for 2 st row print 1 1
   * for 3
   * *
   *
   * @param c
   * @param r
   * @return
   */
  def pascal(c: Int, r: Int): Int = {
    if(c == 0 || c == r) 1
    else pascal(c-1,r - 1) + pascal(c,r-1)
 }
  /**
   * Exercise 2
   */

  def balance(chars: List[Char]): Boolean = {
    def f(chars: List[Char], numOpens: Int): Boolean = {
      if (chars.isEmpty) {
        numOpens == 0
      } else {
        val h = chars.head
        val n =
          if (h == '(') numOpens + 1
          else if (h == ')') numOpens - 1
          else numOpens
        if (n >= 0) f(chars.tail, n)
        else false
      }
    }
    f(chars, 0)
  }
  /**
   * Exercise 3
   */
  def countChange(money: Int, coins: List[Int]): Int = {
    def findCombinationsCount(money: Int, coins: List[Int], coinCheckIndex: Int): Int =
      if (money == 0) 1
      else if (money < 0) 0 // coin is bigger than remaining amount of money
      else if (coins.length == coinCheckIndex) 0 // all the coins are used
      else {
        val usingFirstCoin = findCombinationsCount(money - coins.apply(coinCheckIndex), coins, coinCheckIndex)
        val usingRestCoins = findCombinationsCount(money, coins, coinCheckIndex + 1)

        usingFirstCoin + usingRestCoins
      }

    findCombinationsCount(money, coins, 0)
  }

}
