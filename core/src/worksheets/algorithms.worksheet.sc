import scala.annotation.tailrec
import scala.compiletime.ops.boolean

trait Graph[V, E] {
  def vertices: Set[V];
  def neighbours(vertex: V): Set[(V, E)]
}

// Oriented graph without cycle
def trainGraph: Graph[String, Double] = new Graph[String, Double] {
  def vertices: Set[String] = Set("Paris", "Lyon", "Bordeaux")
  def neighbours(vertex : String): Set[(String, Double)] = vertex match {
    case "Paris" => Set(("Lyon", 450), ("Bordeaux", 300))
    case "Lyon" => Set(("Bordeaux", 200))
    case "Bordeaux" => Set.empty
    case _ => Set.empty
  }
}

// Oriented graph with cycle
def orientedCycleGraph: Graph[String, Any] = new Graph[String, Any] {
  def vertices: Set[String] = Set("A", "B", "C", "D")

  def neighbours(vertex: String): Set[(String, Any)] = vertex match {
    case "A" => Set(("B", ())) 
    case "B" => Set(("C", ())) 
    case "C" => Set(("A", ()), ("D", ())) 
    case "D" => Set.empty 
    case _   => Set.empty
  }
}

// Non-oriented graph with cycle (A -- B -- D -- E -- A)
def noGraph: Graph[String, Double] = new Graph[String, Double] {
  def vertices: Set[String] = Set("A", "B", "C", "D", "E", "Z", "W")

  def neighbours(vertex: String): Set[(String, Double)] = vertex match {
    case "A" => Set(("B", 2.0), ("E", 5.0))
    case "B" => Set(("A", 1.5), ("C", 1.0), ("D", 1.3))
    case "C" => Set(("B", 3.2))
    case "D" => Set(("B", 1.2), ("E", 3.1))
    case "E" => Set(("A", 1.0), ("D", 2.0))

    // 2 independant vertices
    case "Z" => Set(("W", 1.0))
    case "W" => Set(("Z", 1.0))

    case _ => Set.empty
  }
}

trainGraph.vertices
trainGraph.neighbours("Paris")
trainGraph.neighbours("Bordeaux")

// Depth-First Search
def DFS[V, E](G: Graph[V, E], v: V) : Set[V] = {
  val visited = Set.empty[V]
  
  @tailrec
  def dfsHelper(visited: Set[V], stack: List[V]) : Set[V] = stack match
    case Nil => visited
    case head :: tail =>
      if (visited.contains(head)) {
        dfsHelper(visited, tail)
      } else {
        val neighboursVertices = G.neighbours(head).map(_._1) 

        // LIFO: Last In First Out --> Stack
        val newStack = neighboursVertices.toList ++ tail

        dfsHelper(visited + head, newStack )
      }
  dfsHelper(Set.empty[V],List(v))
}

DFS(trainGraph, "Bordeaux")
DFS(trainGraph, "Paris")
DFS(trainGraph, "Lyon")
DFS(noGraph, "A")
DFS(noGraph, "E")
DFS(noGraph, "W")

// Breadth First Search
def BFS[V,E](G: Graph[V,E], v:V): Set[V] = {
  val visited = Set.empty[V]
  @tailrec
  def bfsHelper(visited: Set[V], queue: List[V]) : Set[V] = queue match 
    case Nil => visited // Queue empty
    case head :: tail => 
      if (visited.contains(head)) { // Already visited, go to the next one
        bfsHelper(visited, tail)
      } else {
        val neighboursVertices = G.neighbours(head).map(_._1)

        // FIFO : First In First Out --> Queue
        val newQueue = tail ++ neighboursVertices.toList

        bfsHelper(visited + head, newQueue )
      }
  bfsHelper(Set.empty[V], List(v))     
}

BFS(trainGraph, "Bordeaux")
BFS(trainGraph, "Paris")
BFS(trainGraph, "Lyon")
BFS(noGraph, "A")
BFS(noGraph, "E")
BFS(noGraph, "Z")

// Cycle detection for oriented graph with DFS and vertix color state (white, gray, black)
def hasDirectedCycle[V,E](G: Graph[V,E], v:V): Boolean = {

  /* 
  3 colors : 
    White: Unvisited
    Gray: On the DFS path 
    Black: Fully explored
    */
  enum State: 
    case White, Gray, Black
  
  /*
  Enter = First time we discover a vertex 
  Exit = Done exploring
  */
  enum Action[+V]:
    case Enter(vertex: V)
    case Exit(vertex: V)

  @tailrec 
  def directedCycleHelper(stack: List[Action[V]], state: Map[V, State]): Boolean = stack match 
    case Nil => false // No cycle detected
    case head :: tail => head match 
      case Action.Enter(v) => 

        // We retrieve the color of the vertex 
        // Otherwise, we add that vertex to the list with the color white
        val color = state.getOrElse(v, State.White) 
        if (color == State.Gray) { // Vertex is already on the DFS path -> Back edge
          true // Cycle detected
        }
        else if (color == State.Black) { // Vertex already fully explored, we can skip
          directedCycleHelper(tail, state)
        }
        else { // New white vertex never visited
          val newState = state + (v -> State.Gray) // Mark as gray, add on the DFS path
          val neighbours = G.neighbours(v).map(_._1).toList // Get all its neighbours and keep only vertices
          val neighboursActions = neighbours.map(Action.Enter(_)) // Add all vertices with Enter action
          val newStack = neighboursActions ++ (Action.Exit(v) :: tail)
          directedCycleHelper(newStack, newState)
        }
      case Action.Exit(v) => // All neighbours are visited
        val newState = state + (v -> State.Black) // Mark vertex as black
        directedCycleHelper(tail, newState)

  // Start DFS from v with an empty color map (everything implicitly white)
  directedCycleHelper(List(Action.Enter(v)), Map.empty[V, State])
}

hasDirectedCycle(trainGraph, "Paris")
hasDirectedCycle(trainGraph, "Lyon")
hasDirectedCycle(orientedCycleGraph, "A")
hasDirectedCycle(orientedCycleGraph, "D")

// Cycle detection for unoriented graph with DFS
def hasUndirectedCycle[V,E](G: Graph[V,E], v:V): Boolean = {
  @tailrec 
  def undirectedCycleHelper(stack: List[(V, Option[V])], visited: Set[V]): Boolean = stack match
    case Nil => false
    case (vertex, parent) :: tail =>
      if (visited.contains(vertex)) { // Vertex already visited from a different path
        true // Cycle detected
      } else {
        val neighbours = G.neighbours(vertex).map(_._1).toList 

        // We remove the parent vertex because A -- B is not a cycle
        val toExplore = neighbours.filterNot(neighbour => parent.contains(neighbour))
        val newStack = toExplore.map(neighbour => (neighbour, Some(vertex))) ++ tail
        undirectedCycleHelper(newStack, visited + vertex)
      }
  undirectedCycleHelper(List((v, None)), Set.empty[V])
  }

hasUndirectedCycle(noGraph, "A")
hasUndirectedCycle(noGraph, "Z")

def dijkstra[V](G: Graph[V, Double], source: V): Map[V, (Double, Option[V])] = {

  @tailrec
  def loop(
    // frontier: candidates not yet finalized -> (vertex, tentative distance, predecessor)
    frontier: List[(V, Double, Option[V])],
    // finalized: shortest distance + predecessor, once confirmed minimal
    finalized: Map[V, (Double, Option[V])]
  ): Map[V, (Double, Option[V])] = frontier match {
    case Nil => finalized // nothing left to process, all reachable vertices are finalized

    case _ =>
      // extract the candidate with the smallest distance 
      val (vertex, dist, pred) = frontier.minBy(_._2)
      val rest = frontier.filterNot(_ == (vertex, dist, pred))

      if (finalized.contains(vertex)) {
        // stale entry: vertex was already finalized with a shorter distance earlier
        loop(rest, finalized)
      } else {
        // distance is now guaranteed minimal for vertex
        val newFinalized = finalized + (vertex -> (dist, pred))

        // relax neighbours: propose new tentative distances through this vertex
        val neighbourUpdates = G.neighbours(vertex).toList.collect {
          case (neighbour, weight) if !newFinalized.contains(neighbour) =>
            (neighbour, dist + weight, Some(vertex)) // remember we arrived via vertex
        }
        loop(rest ++ neighbourUpdates, newFinalized)
      }
  }
  // start from source: distance 0, no predecessor
  loop(List((source, 0, None)), Map.empty[V, (Double, Option[V])])
}

// Walks the predecessor chain backwards from target to source
def reconstructPath[V](result: Map[V, (Double, Option[V])], target: V): List[(V, Double)] = {

  @tailrec
  def loop(current: V, acc: List[(V, Double)]): List[(V, Double)] = result.get(current) match {
    case Some((dist, Some(pred))) => loop(pred, (current, dist) :: acc) // keep walking back
    case Some((dist, None))       => (current, dist) :: acc            // reached source
    case None                     => acc                                // unknown vertex, stop
  }

  loop(target, Nil)
}

val result1 = dijkstra(trainGraph, "Paris")
reconstructPath(result1, "Lyon")
reconstructPath(result1, "Bordeaux")

val result2 = dijkstra(noGraph, "A")
reconstructPath(result2, "C")
reconstructPath(result2, "E")
reconstructPath(result2, "Z")




  

