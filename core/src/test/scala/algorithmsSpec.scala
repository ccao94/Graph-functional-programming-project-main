import org.scalatest.flatspec.AnyFlatSpec

class AlgorithsSpec extends AnyFlatSpec {

  // == Graph definition ==
  // Oriented graph with cycle A -- B -- C -- A
  val cyclicOrientedGraph = new Graph[String, Double] {
      val vertices: Set[String] = Set("A", "B", "C", "D")
      def neighbours(vertex: String): Set[(String, Double)] = vertex match {
        case "A" => Set(("B", 2.0)) 
        case "B" => Set(("C", 1.5)) 
        case "C" => Set(("A", 1.0), ("D", 0.5)) 
        case "D" => Set.empty 
        case _   => Set.empty
      }
    }

  // Acyclic oriented graph 
  val acyclicOrientedGraph = new Graph[String, Double] {
    val vertices: Set[String] = Set("A", "B", "C","D")
    def neighbours(vertex: String): Set[(String, Double)] = vertex match {
      case "A" => Set(("B", 1.0), ("D", 3.0))
      case "B" => Set(("C", 2.0))
      case _   => Set.empty
    }
  }

  // Cyclic unoriented graph 
  val cyclicUnorientedGraph = new Graph[String, Double] {
    val vertices: Set[String] = Set("A", "B", "C", "D", "E")

    def neighbours(vertex: String): Set[(String, Double)] = vertex match {
      case "A" => Set(("B", 2.0), ("E", 5.0))
      case "B" => Set(("A", 1.5), ("C", 1.0), ("D", 1.3))
      case "C" => Set(("B", 3.2))
      case "D" => Set(("B", 1.2), ("E", 3.1))
      case "E" => Set(("A", 1.0), ("D", 2.0))
      case _ => Set.empty
    }
  }

  // Acyclic unoriented graph
  val acyclicUnorientedGraph = new Graph[String, Double] {
    val vertices: Set[String] = Set("A", "B", "C", "D")

    def neighbours(vertex: String): Set[(String, Double)] = vertex match {
      case "A" => Set(("B", 2.0))
      case "B" => Set(("A", 2.0), ("C", 1.0), ("D", 1.3))
      case "C" => Set(("B", 1.0))
      case "D" => Set(("B", 1.3))
      case _ => Set.empty
    }
  }

  // == Algorithms test ==
  
  // DFS Test
  "DFS" should "find all reacheable vertices in the acyclic oriented graph" in {
    val visited = Algorithms.DFS(acyclicOrientedGraph, "A") 
    assert(visited == Set("A", "B", "C", "D"))
  }

  "DFS" should "find all reacheable vertices in the cyclic oriented graph" in {
  val visited = Algorithms.DFS(cyclicOrientedGraph, "A") 
  assert(visited == Set("A", "B", "C", "D"))
  }

  "DFS" should "find all reacheable vertices in the acyclic unoriented graph" in {
    val visited = Algorithms.DFS(acyclicUnorientedGraph, "A") 
    assert(visited == Set("A", "B", "C", "D"))
  }

  "DFS" should "find all reacheable vertices in the cyclic unoriented graph" in {
    val visited = Algorithms.DFS(cyclicUnorientedGraph, "A") 
    assert(visited == Set("A", "B", "C", "D", "E"))
  }

  // BFS Test
  "BFS" should "find all reacheable vertices in the acyclic oriented graph" in {
  val visited = Algorithms.BFS(acyclicOrientedGraph, "A") 
  assert(visited == Set("A", "B", "C", "D"))
  }

  "BFS" should "find all reacheable vertices in the cyclic oriented graph" in {
  val visited = Algorithms.BFS(cyclicOrientedGraph, "A") 
  assert(visited == Set("A", "B", "C", "D"))
  }

  "BFS" should "find all reacheable vertices in the acyclic unoriented graph" in {
    val visited = Algorithms.BFS(acyclicUnorientedGraph, "A") 
    assert(visited == Set("A", "B", "C", "D"))
  }

  "BFS" should "find all reacheable vertices in the cyclic unoriented graph" in {
    val visited = Algorithms.BFS(cyclicUnorientedGraph, "A") 
    assert(visited == Set("A", "B", "C", "D", "E"))
  }

  "Cycle detection" should "detect cycle in a cyclic oriented graph" in {
    val hasCycle = Algorithms.hasDirectedCycle(cyclicOrientedGraph, "A")
    assert (hasCycle == true)
  }

  "Cycle detection" should "not detect cycle in a acyclic oriented graph" in {
    val hasCycle = Algorithms.hasDirectedCycle(acyclicOrientedGraph, "A")
    assert (hasCycle == false)
  }

  "Cycle detection" should "detect cycle in a cyclic unoriented graph" in {
    val hasCycle = Algorithms.hasUndirectedCycle(cyclicUnorientedGraph, "A")
    assert (hasCycle == true)
  }

  "Cycle detection" should "not detect cycle in a acyclic unoriented graph" in {
    val hasCycle = Algorithms.hasUndirectedCycle(acyclicUnorientedGraph, "A")
    assert (hasCycle == false)
  }

  "dijkstra" should "compute distances correctly on acyclicOrientedGraph" in {
    val results = Algorithms.dijkstra(acyclicOrientedGraph, "A")
    assert(results("A") == (0.0, None))
    assert(results("B") == (1.0, Some("A")))
    assert(results("C") == (3.0, Some("B")))
    assert(results("D") == (3.0, Some("A")))
  }

  "reconstructPath" should "rebuild paths correctly on acyclicOrientedGraph" in {
    val results = Algorithms.dijkstra(acyclicOrientedGraph, "A")
    val pathToC = Algorithms.reconstructPath(results, "C")
    assert(pathToC == List(("A", 0.0), ("B", 1.0), ("C", 3.0)))
    val pathToD = Algorithms.reconstructPath(results, "D")
    assert(pathToD == List(("A", 0.0), ("D", 3.0)))
  }
}