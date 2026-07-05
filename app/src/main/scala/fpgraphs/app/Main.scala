package fpgraphs.app

import zio.*
import scala.annotation.tailrec

// --- Local graph type ---
// Temporary until core graph library is merged.
// Uses the same immutable Map approach as course worksheets.

case class RailNetwork(adjacency: Map[String, Set[(String, Int)]]):

  def vertices: Set[String] =
    adjacency.keySet ++ adjacency.values.flatMap(_.map(_._1))

  def neighbours(vertex: String): Set[(String, Int)] =
    adjacency.getOrElse(vertex, Set.empty)

  def addEdge(from: String, to: String, distance: Int): RailNetwork =
    val current = adjacency.getOrElse(from, Set.empty)
    RailNetwork(
      adjacency
        .updated(from, current + ((to, distance)))
        .updatedWith(to)(existing => Some(existing.getOrElse(Set.empty)))
    )

  def removeEdge(from: String, to: String): RailNetwork =
    val current = adjacency.getOrElse(from, Set.empty)
    RailNetwork(adjacency.updated(from, current.filterNot(_._1 == to)))

  def hasVertex(vertex: String): Boolean = vertices.contains(vertex)

  def edgeList: List[(String, String, Int)] =
    (for
      (from, ns) <- adjacency.toList
      (to, w)    <- ns.toList
    yield (from, to, w)).sortBy(_._1)

end RailNetwork

object RailNetwork:
  def empty: RailNetwork = RailNetwork(Map.empty)
end RailNetwork

// --- Traversal algorithms ---
// Local tail-recursive implementations following worksheet approach.
// Will be replaced by imports from fpgraphs.operations once merged.

object Algorithms:

  def dfs(start: String, neighbours: String => Set[(String, Int)]): List[String] =
    @tailrec
    def loop(stack: List[String], visited: Set[String], result: List[String]): List[String] =
      stack match
        case Nil => result.reverse
        case head :: tail =>
          if visited.contains(head) then loop(tail, visited, result)
          else
            val next = neighbours(head).map(_._1).toList.filterNot(visited)
            loop(next ++ tail, visited + head, head :: result)
    loop(List(start), Set.empty, Nil)

  def bfs(start: String, neighbours: String => Set[(String, Int)]): List[String] =
    @tailrec
    def loop(queue: List[String], visited: Set[String], result: List[String]): List[String] =
      queue match
        case Nil => result.reverse
        case head :: tail =>
          if visited.contains(head) then loop(tail, visited, result)
          else
            val next = neighbours(head).map(_._1).toList.filterNot(visited)
            loop(tail ++ next, visited + head, head :: result)
    loop(List(start), Set.empty, Nil)

end Algorithms

// --- ZIO Application ---
// The graph is passed as a parameter — no mutable state.
// Side effects are managed through ZIO effects.

object Main extends ZIOAppDefault:

  def run: ZIO[Any, Throwable, Unit] = for
    _ <- Console.printLine("══════════════════════════════════════")
    _ <- Console.printLine("  Functional Graphs - Rail Network")
    _ <- Console.printLine("══════════════════════════════════════")
    _ <- mainMenu(exampleNetwork)
  yield ()

  private def mainMenu(graph: RailNetwork): ZIO[Any, Throwable, Unit] = for
    _      <- Console.printLine(s"\n-- Menu -- (${graph.vertices.size} stations, ${graph.edgeList.size} connections)")
    _      <- Console.printLine("1. Add a connection")
    _      <- Console.printLine("2. Remove a connection")
    _      <- Console.printLine("3. Show network")
    _      <- Console.printLine("4. DFS traversal")
    _      <- Console.printLine("5. BFS traversal")
    _      <- Console.printLine("6. Reset to example")
    _      <- Console.printLine("q. Quit")
    _      <- Console.print("> ")
    choice <- Console.readLine
    _      <- choice.trim match
      case "1" => addEdgeMenu(graph).flatMap(mainMenu)
      case "2" => removeEdgeMenu(graph).flatMap(mainMenu)
      case "3" => showNetwork(graph) *> mainMenu(graph)
      case "4" => traversalMenu(graph, "DFS") *> mainMenu(graph)
      case "5" => traversalMenu(graph, "BFS") *> mainMenu(graph)
      case "6" => Console.printLine("Network reset.") *> mainMenu(exampleNetwork)
      case "q" => Console.printLine("Bye!")
      case _   => Console.printLine("Unknown option.") *> mainMenu(graph)
  yield ()

  private def addEdgeMenu(graph: RailNetwork): ZIO[Any, Throwable, RailNetwork] = for
    _    <- Console.print("From station: ")
    from <- Console.readLine.map(_.trim)
    _    <- Console.print("To station: ")
    to   <- Console.readLine.map(_.trim)
    _    <- Console.print("Distance (km): ")
    dStr <- Console.readLine.map(_.trim)
    result <- ZIO.attempt(dStr.toInt).foldZIO(
      _    => Console.printLine("Invalid number.").as(graph),
      dist => Console.printLine(s"Added: $from -> $to ($dist km)").as(graph.addEdge(from, to, dist))
    )
  yield result

  private def removeEdgeMenu(graph: RailNetwork): ZIO[Any, Throwable, RailNetwork] = for
    _    <- Console.print("From station: ")
    from <- Console.readLine.map(_.trim)
    _    <- Console.print("To station: ")
    to   <- Console.readLine.map(_.trim)
    _    <- Console.printLine(s"Removed: $from -> $to")
  yield graph.removeEdge(from, to)

  private def showNetwork(graph: RailNetwork): ZIO[Any, Throwable, Unit] = for
    _ <- Console.printLine(s"\nStations: ${graph.vertices.toList.sorted.mkString(", ")}")
    _ <- ZIO.foreachDiscard(graph.edgeList) { (from, to, w) =>
      Console.printLine(s"  $from -> $to  ($w km)")
    }
  yield ()

  private def traversalMenu(graph: RailNetwork, mode: String): ZIO[Any, Throwable, Unit] = for
    _     <- Console.print("Start station: ")
    start <- Console.readLine.map(_.trim)
    _ <-
      if !graph.hasVertex(start) then Console.printLine(s"Station '$start' not found.")
      else
        val visited = mode match
          case "DFS" => Algorithms.dfs(start, graph.neighbours)
          case _     => Algorithms.bfs(start, graph.neighbours)
        Console.printLine(s"$mode from $start: ${visited.mkString(" -> ")}")
  yield ()

  private val exampleNetwork: RailNetwork =
    RailNetwork.empty
      .addEdge("Paris", "Lyon", 465)
      .addEdge("Paris", "Bordeaux", 584)
      .addEdge("Paris", "Lille", 225)
      .addEdge("Lyon", "Marseille", 315)
      .addEdge("Lyon", "Nice", 472)
      .addEdge("Bordeaux", "Toulouse", 244)
      .addEdge("Toulouse", "Marseille", 405)
      .addEdge("Marseille", "Nice", 199)
      .addEdge("Lille", "Paris", 225)

end Main