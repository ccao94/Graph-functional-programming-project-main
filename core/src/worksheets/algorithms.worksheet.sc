import scala.annotation.tailrec
import scala.compiletime.ops.boolean

trait Graph[V, E] {
  def vertices: Set[V];
  def neighbours(vertex: V): Set[(V, E)]
}

// Oriented graph without cycle
def trainGraph: Graph[String, Int] = new Graph[String, Int] {
  def vertices: Set[String] = Set("Paris", "Lyon", "Bordeaux")
  def neighbours(vertex : String): Set[(String, Int)] = vertex match {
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
def noGraph: Graph[String, Any] = new Graph[String, Any] {
  def vertices: Set[String] = Set("A", "B", "C", "D", "E", "Z", "W")

  def neighbours(vertex: String): Set[(String, Any)] = vertex match {
    case "A" => Set(("B", ()), ("E", ()))
    case "B" => Set(("A", ()), ("C", ()), ("D", ()))
    case "C" => Set(("B", ()))
    case "D" => Set(("B", ()), ("E", ()))
    case "E" => Set(("A", ()), ("D", ()))

    // 2 independant vertices
    case "Z" => Set(("W", ()))
    case "W" => Set(("Z", ()))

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


def hasCycle[V,E](G: Graph[V,E]): Boolean = {
  return true
}





  

