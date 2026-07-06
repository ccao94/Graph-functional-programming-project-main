package fpgraphs.algorithms

import org.scalatest.flatspec.AnyFlatSpec

class AlgorithmsSpec extends AnyFlatSpec {

  // Oriented graph with cycle A -> B -> C -> A
  val cyclicOriented: String => List[(String, Double)] = {
    case "A" => List(("B", 2.0))
    case "B" => List(("C", 1.5))
    case "C" => List(("A", 1.0), ("D", 0.5))
    case "D" => List.empty
    case _   => List.empty
  }

  // Acyclic oriented graph
  val acyclicOriented: String => List[(String, Double)] = {
    case "A" => List(("B", 1.0), ("D", 3.0))
    case "B" => List(("C", 2.0))
    case _   => List.empty
  }

  // Cyclic unoriented graph
  val cyclicUnoriented: String => List[(String, Double)] = {
    case "A" => List(("B", 2.0), ("E", 5.0))
    case "B" => List(("A", 1.5), ("C", 1.0), ("D", 1.3))
    case "C" => List(("B", 3.2))
    case "D" => List(("B", 1.2), ("E", 3.1))
    case "E" => List(("A", 1.0), ("D", 2.0))
    case _   => List.empty
  }

  // Acyclic unoriented graph
  val acyclicUnoriented: String => List[(String, Double)] = {
    case "A" => List(("B", 2.0))
    case "B" => List(("A", 2.0), ("C", 1.0), ("D", 1.3))
    case "C" => List(("B", 1.0))
    case "D" => List(("B", 1.3))
    case _   => List.empty
  }

  // == Algorithms tests ==

  // DFS
  "DFS" should "find all reachable vertices in the acyclic oriented graph" in {
    assert(Algorithms.DFS(acyclicOriented, "A") == Set("A", "B", "C", "D"))
  }

  it should "find all reachable vertices in the cyclic oriented graph" in {
    assert(Algorithms.DFS(cyclicOriented, "A") == Set("A", "B", "C", "D"))
  }

  it should "find all reachable vertices in the acyclic unoriented graph" in {
    assert(Algorithms.DFS(acyclicUnoriented, "A") == Set("A", "B", "C", "D"))
  }

  it should "find all reachable vertices in the cyclic unoriented graph" in {
    assert(Algorithms.DFS(cyclicUnoriented, "A") == Set("A", "B", "C", "D", "E"))
  }

  // BFS
  "BFS" should "find all reachable vertices in the acyclic oriented graph" in {
    assert(Algorithms.BFS(acyclicOriented, "A") == Set("A", "B", "C", "D"))
  }

  it should "find all reachable vertices in the cyclic oriented graph" in {
    assert(Algorithms.BFS(cyclicOriented, "A") == Set("A", "B", "C", "D"))
  }

  it should "find all reachable vertices in the acyclic unoriented graph" in {
    assert(Algorithms.BFS(acyclicUnoriented, "A") == Set("A", "B", "C", "D"))
  }

  it should "find all reachable vertices in the cyclic unoriented graph" in {
    assert(Algorithms.BFS(cyclicUnoriented, "A") == Set("A", "B", "C", "D", "E"))
  }

  // Cycle detection
  "Cycle detection" should "detect a cycle in a cyclic oriented graph" in {
    assert(Algorithms.hasDirectedCycle(cyclicOriented, "A"))
  }

  it should "not detect a cycle in an acyclic oriented graph" in {
    assert(!Algorithms.hasDirectedCycle(acyclicOriented, "A"))
  }

  it should "detect a cycle in a cyclic unoriented graph" in {
    assert(Algorithms.hasUndirectedCycle(cyclicUnoriented, "A"))
  }

  it should "not detect a cycle in an acyclic unoriented graph" in {
    assert(!Algorithms.hasUndirectedCycle(acyclicUnoriented, "A"))
  }

  // Dijkstra
  "dijkstra" should "compute distances correctly on the acyclic oriented graph" in {
    val results = Algorithms.dijkstra(acyclicOriented, "A")
    assert(results("A") == (0.0, None))
    assert(results("B") == (1.0, Some("A")))
    assert(results("C") == (3.0, Some("B")))
    assert(results("D") == (3.0, Some("A")))
  }

  "reconstructPath" should "rebuild paths correctly on the acyclic oriented graph" in {
    val results = Algorithms.dijkstra(acyclicOriented, "A")
    val pathToC = Algorithms.reconstructPath(results, "C")
    assert(pathToC == List(("A", 0.0), ("B", 1.0), ("C", 3.0)))
    val pathToD = Algorithms.reconstructPath(results, "D")
    assert(pathToD == List(("A", 0.0), ("D", 3.0)))
  }
}
