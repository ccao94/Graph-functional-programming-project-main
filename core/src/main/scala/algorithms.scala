package fpgraphs.algorithms
import scala.annotation.tailrec

// Graph operations, INDEPENDENT of any graph structure.

object Algorithms {

  // Depth-First Search
  def DFS[V](neighbours: V => List[(V, Double)], v: V): Set[V] = {

    @tailrec
    def dfsHelper(visited: Set[V], stack: List[V]): Set[V] = stack match
      case Nil => visited
      case head :: tail =>
        if (visited.contains(head)) {
          dfsHelper(visited, tail)
        } else {

          // We retrieve head's neighbours and we keep only vertices (not the weight)
          val neighboursVertices = neighbours(head).map(_._1)

          // LIFO: Last In First Out --> Stack
          val newStack = neighboursVertices ++ tail

          dfsHelper(visited + head, newStack)
        }

    dfsHelper(Set.empty[V], List(v))
  }

  // Breadth First Search
  def BFS[V](neighbours: V => List[(V, Double)], v: V): Set[V] = {

    @tailrec
    def bfsHelper(visited: Set[V], queue: List[V]): Set[V] = queue match
      case Nil => visited // Queue empty
      case head :: tail =>
        if (visited.contains(head)) { // Already visited, go to the next one
          bfsHelper(visited, tail)
        } else {
          val neighboursVertices = neighbours(head).map(_._1)

          // FIFO : First In First Out --> Queue
          val newQueue = tail ++ neighboursVertices

          bfsHelper(visited + head, newQueue)
        }

    bfsHelper(Set.empty[V], List(v))
  }

  // Cycle detection for oriented graph with DFS and vertex color state (white, gray, black)
  def hasDirectedCycle[V](neighbours: V => List[(V, Double)], v: V): Boolean = {

    /*
    3 colors :
      White: Unvisited
      Gray:  On the DFS path
      Black: Fully explored
    */
    enum State:
      case White, Gray, Black

    /*
    Enter = First time we discover a vertex
    Exit  = Done exploring
    */
    enum Action[+W]:
      case Enter(vertex: W)
      case Exit(vertex: W)

    @tailrec
    def directedCycleHelper(stack: List[Action[V]], state: Map[V, State]): Boolean = stack match
      case Nil => false // No cycle detected
      case head :: tail => head match
        case Action.Enter(v) =>
          // Retrieve the color of the vertex (White by default if unknown)
          val color = state.getOrElse(v, State.White)
          if (color == State.Gray) { // Vertex already on the DFS path -> back edge
            true // Cycle detected
          }
          else if (color == State.Black) { // Already fully explored, skip
            directedCycleHelper(tail, state)
          }
          else { // New white vertex never visited
            val newState          = state + (v -> State.Gray) // mark gray, on the DFS path
            val neighbourVertices  = neighbours(v).map(_._1)   // keep only the vertices
            val neighboursActions  = neighbourVertices.map(Action.Enter(_))
            val newStack           = neighboursActions ++ (Action.Exit(v) :: tail)
            directedCycleHelper(newStack, newState)
          }
        case Action.Exit(v) => // All neighbours visited
          val newState = state + (v -> State.Black) // mark vertex black
          directedCycleHelper(tail, newState)

    // Start DFS from v with an empty color map (everything implicitly white)
    directedCycleHelper(List(Action.Enter(v)), Map.empty[V, State])
  }

  // Cycle detection for unoriented graph with DFS
  def hasUndirectedCycle[V](neighbours: V => List[(V, Double)], v: V): Boolean = {

    @tailrec
    def undirectedCycleHelper(stack: List[(V, Option[V])], visited: Set[V]): Boolean = stack match
      case Nil => false
      case (vertex, parent) :: tail =>
        if (visited.contains(vertex)) { // Vertex already visited from a different path
          true // Cycle detected
        } else {
          val neighbourVertices = neighbours(vertex).map(_._1)

          // Remove the parent vertex because A -- B is not a cycle
          val toExplore = neighbourVertices.filterNot(n => parent.contains(n))
          val newStack  = toExplore.map(n => (n, Some(vertex))) ++ tail
          undirectedCycleHelper(newStack, visited + vertex)
        }

    undirectedCycleHelper(List((v, None)), Set.empty[V])
  }

  // Dijkstra shortest paths (tail recursive) from a single source, non-negative weights
  def dijkstra[V](neighbours: V => List[(V, Double)], source: V): Map[V, (Double, Option[V])] = {

    @tailrec
    def loop(
      // frontier: candidates not yet finalized -> (vertex, tentative distance, predecessor)
      frontier: List[(V, Double, Option[V])],
      // finalized: shortest distance + predecessor, once confirmed minimal
      finalized: Map[V, (Double, Option[V])]
    ): Map[V, (Double, Option[V])] = frontier match {
      case Nil => finalized // all reachable vertices are finalized

      case _ =>
        // extract the candidate with the smallest distance
        val (vertex, dist, pred) = frontier.minBy(_._2)
        val rest = frontier.filterNot(_ == (vertex, dist, pred))

        if (finalized.contains(vertex)) {
          // stale entry: vertex already finalized with a shorter distance
          loop(rest, finalized)
        } else {
          // distance is now guaranteed minimal for vertex
          val newFinalized = finalized + (vertex -> (dist, pred))

          // relax neighbours: propose new tentative distances through this vertex
          val neighbourUpdates = neighbours(vertex).collect {
            case (neighbour, weight) if !newFinalized.contains(neighbour) =>
              (neighbour, dist + weight, Some(vertex)) // remember we arrived via vertex
          }
          loop(rest ++ neighbourUpdates, newFinalized)
        }
    }

    // start from source: distance 0.0, no predecessor
    loop(List((source, 0.0, None)), Map.empty[V, (Double, Option[V])])
  }

  // Walks the predecessor chain backwards from target to source
  def reconstructPath[V](result: Map[V, (Double, Option[V])], target: V): List[(V, Double)] = {

    @tailrec
    def loop(current: V, acc: List[(V, Double)]): List[(V, Double)] = result.get(current) match {
      case Some((dist, Some(pred))) => loop(pred, (current, dist) :: acc) // keep walking back
      case Some((dist, None))       => (current, dist) :: acc              // reached source
      case None                     => acc                                 // unknown vertex, stop
    }

    loop(target, Nil)
  }
}
