package fpgraphs.app

import zio.*
import fpgraphs.graph.*
import fpgraphs.algorithms.Algorithms

// ZIO Application - European rail network scenario. Graph is passed as parameter to mainMenu (no var).
object MainApp extends ZIOAppDefault {

  def run: ZIO[ZIOAppArgs & Scope, Any, Any] =
    for {
      _ <- Console.printLine("==================================")
      _ <- Console.printLine("  Functional Graphs - Rail Network")
      _ <- Console.printLine("==================================")
      _ <- mainMenu(exampleNetwork)
    } yield ()

  private def mainMenu(graph: Graph[String]): ZIO[Any, Throwable, Unit] =
    for {
      _ <- Console.printLine(
        s"\n-- Menu (${graph.vertices.size} stations, ${graph.edges.size} connections) --")
      _ <- Console.printLine("1. Add connection")
      _ <- Console.printLine("2. Remove connection")
      _ <- Console.printLine("3. Show network")
      _ <- Console.printLine("4. DFS reachable stations")
      _ <- Console.printLine("5. BFS reachable stations")
      _ <- Console.printLine("6. Shortest path (Dijkstra)")
      _ <- Console.printLine("7. Reset")
      _ <- Console.printLine("q. Quit")
      _ <- Console.print("> ")
      choice <- Console.readLine
      _ <- choice.trim match {
        case "1" => addEdge(graph).flatMap(mainMenu)
        case "2" => removeEdge(graph).flatMap(mainMenu)
        case "3" => showNetwork(graph) *> mainMenu(graph)
        case "4" => traversal(graph, "DFS") *> mainMenu(graph)
        case "5" => traversal(graph, "BFS") *> mainMenu(graph)
        case "6" => shortestPath(graph) *> mainMenu(graph)
        case "7" => Console.printLine("Reset.") *> mainMenu(exampleNetwork)
        case "q" => Console.printLine("Bye!")
        case _   => Console.printLine("Unknown option.") *> mainMenu(graph)
      }
    } yield ()

  // Pattern matching inside for-comprehension
  private def addEdge(graph: Graph[String]): ZIO[Any, Throwable, Graph[String]] =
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
      updated: Graph[String] = maybeDist match {
        case None    => graph
        case Some(d) => graph.addEdge(Edge(from, to, d))
      }
      _ <- Console.printLine(output)
    } yield updated

  private def removeEdge(graph: Graph[String]): ZIO[Any, Throwable, Graph[String]] =
    for {
      _    <- Console.print("From: ")
      from <- Console.readLine.map(_.trim)
      _    <- Console.print("To: ")
      to   <- Console.readLine.map(_.trim)
      _    <- Console.printLine(s"Removed: $from -> $to")
    } yield graph.removeEdgesBetween(from, to)

  private def showNetwork(graph: Graph[String]): ZIO[Any, Throwable, Unit] =
    for {
      _ <- Console.printLine(
        s"\nStations: ${graph.vertices.toList.sorted.mkString(", ")}")
      _ <- ZIO.foreachDiscard(graph.edges.toList.sortBy(e => (e.from, e.to))) { e =>
        Console.printLine(s"  ${e.from} -> ${e.to} (${e.weight.toInt} km)")
      }
    } yield ()

  private def traversal(graph: Graph[String], mode: String): ZIO[Any, Throwable, Unit] =
    for {
      _     <- Console.print("Start station: ")
      start <- Console.readLine.map(_.trim)
      _ <-
        if (!graph.vertices.contains(start)) Console.printLine(s"'$start' not found.")
        else {
          // graph.successors : String => List[(String, Double)] feeds the algorithms
          val reachable = mode match {
            case "DFS" => Algorithms.DFS(graph.successors, start)
            case _     => Algorithms.BFS(graph.successors, start)
          }
          Console.printLine(
            s"$mode reachable from $start: ${reachable.toList.sorted.mkString(", ")}")
        }
    } yield ()

  private def shortestPath(graph: Graph[String]): ZIO[Any, Throwable, Unit] =
    for {
      _    <- Console.print("From: ")
      from <- Console.readLine.map(_.trim)
      _    <- Console.print("To: ")
      to   <- Console.readLine.map(_.trim)
      _ <-
        if (!graph.vertices.contains(from)) Console.printLine(s"'$from' not found.")
        else {
          val results = Algorithms.dijkstra(graph.successors, from)
          results.get(to) match {
            case Some((dist, _)) =>
              val path = Algorithms.reconstructPath(results, to).map(_._1).mkString(" -> ")
              Console.printLine(s"Shortest $from -> $to: $path (${dist.toInt} km)")
            case None =>
              Console.printLine(s"No path from $from to $to.")
          }
        }
    } yield ()

  private val exampleNetwork: Graph[String] =
    DirectedGraph.empty[String]
      .addEdge(Edge("Paris", "Lyon", 465))
      .addEdge(Edge("Paris", "Bordeaux", 584))
      .addEdge(Edge("Paris", "Lille", 225))
      .addEdge(Edge("Lyon", "Marseille", 315))
      .addEdge(Edge("Lyon", "Nice", 472))
      .addEdge(Edge("Bordeaux", "Toulouse", 244))
      .addEdge(Edge("Toulouse", "Marseille", 405))
      .addEdge(Edge("Marseille", "Nice", 199))
      .addEdge(Edge("Lille", "Paris", 225))
}