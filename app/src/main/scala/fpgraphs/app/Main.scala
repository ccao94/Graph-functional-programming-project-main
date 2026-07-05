package fpgraphs.app

import zio.*
import scala.annotation.tailrec

// Temporary graph type ( will be replaced by imports from graph library once the graph branch is merged.)

case class RailGraph(adjacency: Map[String, Set[(String, Int)]]) {

  def vertices: Set[String] =
    adjacency.keySet ++ adjacency.values.flatMap(_.map(_._1))

  def neighbours(vertex: String): Set[(String, Int)] =
    adjacency.getOrElse(vertex, Set.empty)

  def addEdge(from: String, to: String, dist: Int): RailGraph = {
    val current = adjacency.getOrElse(from, Set.empty)
    RailGraph(
      adjacency
        .updated(from, current + ((to, dist)))
        .updatedWith(to)(existing => Some(existing.getOrElse(Set.empty)))
    )
  }

  def removeEdge(from: String, to: String): RailGraph = {
    val current = adjacency.getOrElse(from, Set.empty)
    RailGraph(adjacency.updated(from, current.filterNot(_._1 == to)))
  }

  def hasVertex(v: String): Boolean = vertices.contains(v)

  def edgeList: List[(String, String, Int)] = {
    (for {
      (from, ns) <- adjacency.toList
      (to, w) <- ns.toList
    } yield (from, to, w)).sortBy(_._1)
  }
}

object RailGraph {
  def empty: RailGraph = RailGraph(Map.empty)
}

// ---
// Local DFS/BFS
// ---

object Algorithms {

  def dfs(start: String, neighbours: String => Set[(String, Int)]): List[String] = {
    @tailrec
    def dfsHelper(stack: List[String], visited: Set[String], result: List[String]): List[String] =
      stack match {
        case Nil => result.reverse
        case head :: tail =>
          if (visited.contains(head)) dfsHelper(tail, visited, result)
          else {
            val next = neighbours(head).map(_._1).toList.filterNot(visited)
            dfsHelper(next ++ tail, visited + head, head :: result)
          }
      }
    dfsHelper(List(start), Set.empty, Nil)
  }

  def bfs(start: String, neighbours: String => Set[(String, Int)]): List[String] = {
    @tailrec
    def bfsHelper(queue: List[String], visited: Set[String], result: List[String]): List[String] =
      queue match {
        case Nil => result.reverse
        case head :: tail =>
          if (visited.contains(head)) bfsHelper(tail, visited, result)
          else {
            val next = neighbours(head).map(_._1).toList.filterNot(visited)
            bfsHelper(tail ++ next, visited + head, head :: result)
          }
      }
    bfsHelper(List(start), Set.empty, Nil)
  }
}


// ZIO Application - European rail network scenario. Graph is passed as parameter to mainMenu (no var).

object MainApp extends ZIOAppDefault {

  def run: ZIO[ZIOAppArgs & Scope, Any, Any] =
    for {
      _ <- Console.printLine("══════════════════════════════════")
      _ <- Console.printLine("  Functional Graphs - Rail Network")
      _ <- Console.printLine("══════════════════════════════════")
      _ <- mainMenu(exampleNetwork)
    } yield ()

  private def mainMenu(graph: RailGraph): ZIO[Any, Throwable, Unit] =
    for {
      _ <- Console.printLine(s"\n-- Menu (${graph.vertices.size} stations, ${graph.edgeList.size} connections) --")
      _ <- Console.printLine("1. Add connection")
      _ <- Console.printLine("2. Remove connection")
      _ <- Console.printLine("3. Show network")
      _ <- Console.printLine("4. DFS traversal")
      _ <- Console.printLine("5. BFS traversal")
      _ <- Console.printLine("6. Reset")
      _ <- Console.printLine("q. Quit")
      _ <- Console.print("> ")
      choice <- Console.readLine
      _ <- choice.trim match {
        case "1" => addEdge(graph).flatMap(mainMenu)
        case "2" => removeEdge(graph).flatMap(mainMenu)
        case "3" => showNetwork(graph) *> mainMenu(graph)
        case "4" => traversal(graph, "DFS") *> mainMenu(graph)
        case "5" => traversal(graph, "BFS") *> mainMenu(graph)
        case "6" => Console.printLine("Reset.") *> mainMenu(exampleNetwork)
        case "q" => Console.printLine("Bye!")
        case _   => Console.printLine("Unknown option.") *> mainMenu(graph)
      }
    } yield ()

  // Pattern matching inside for-comprehension
  private def addEdge(graph: RailGraph): ZIO[Any, Throwable, RailGraph] =
    for {
      _     <- Console.print("From: ")
      from  <- Console.readLine.map(_.trim)
      _     <- Console.print("To: ")
      to    <- Console.readLine.map(_.trim)
      _     <- Console.print("Distance (km): ")
      input <- Console.readLine.map(_.trim)
      maybeDist: Option[Int] = input.toIntOption
      output: String = maybeDist match {
        case None    => s"""Bad input: "$input"!"""
        case Some(d) => s"Added: $from -> $to ($d km)"
      }
      updated: RailGraph = maybeDist match {
        case None    => graph
        case Some(d) => graph.addEdge(from, to, d)
      }
      _ <- Console.printLine(output)
    } yield updated

  private def removeEdge(graph: RailGraph): ZIO[Any, Throwable, RailGraph] =
    for {
      _    <- Console.print("From: ")
      from <- Console.readLine.map(_.trim)
      _    <- Console.print("To: ")
      to   <- Console.readLine.map(_.trim)
      _    <- Console.printLine(s"Removed: $from -> $to")
    } yield graph.removeEdge(from, to)

  private def showNetwork(graph: RailGraph): ZIO[Any, Throwable, Unit] =
    for {
      _ <- Console.printLine(s"\nStations: ${graph.vertices.toList.sorted.mkString(", ")}")
      _ <- ZIO.foreachDiscard(graph.edgeList) { (from, to, w) =>
        Console.printLine(s"  $from -> $to ($w km)")
      }
    } yield ()

  private def traversal(graph: RailGraph, mode: String): ZIO[Any, Throwable, Unit] =
    for {
      _     <- Console.print("Start station: ")
      start <- Console.readLine.map(_.trim)
      _ <-
        if (!graph.hasVertex(start)) Console.printLine(s"'$start' not found.")
        else {
          val result = mode match {
            case "DFS" => Algorithms.dfs(start, graph.neighbours)
            case _     => Algorithms.bfs(start, graph.neighbours)
          }
          Console.printLine(s"$mode from $start: ${result.mkString(" -> ")}")
        }
    } yield ()

  private val exampleNetwork: RailGraph =
    RailGraph.empty
      .addEdge("Paris", "Lyon", 465)
      .addEdge("Paris", "Bordeaux", 584)
      .addEdge("Paris", "Lille", 225)
      .addEdge("Lyon", "Marseille", 315)
      .addEdge("Lyon", "Nice", 472)
      .addEdge("Bordeaux", "Toulouse", 244)
      .addEdge("Toulouse", "Marseille", 405)
      .addEdge("Marseille", "Nice", 199)
      .addEdge("Lille", "Paris", 225)
}