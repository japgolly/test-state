package teststate.benchmark

object Main {

  private def run(name: String, run: Int => Unit): Unit = {
    val steps = 100
    println("=" * 80)
    println(s"Running $name benchmark with $steps steps...")
    val start = System.currentTimeMillis()
    run(steps)
    val end = System.currentTimeMillis()
    val elapsed = end - start
    println(s"$name benchmark completed in $elapsed ms.")
  }

  def main(args: Array[String]): Unit = {
    run("Selenium", BenchmarkSelenium.apply)
    run("Playwright", BenchmarkPlaywright.apply)
  }
}
