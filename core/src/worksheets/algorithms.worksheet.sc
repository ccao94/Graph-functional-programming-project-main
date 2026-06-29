import scala.annotation.tailrec

trait Graph[V, E] {
  def vertices: Set[V];
  def neighbours(vertex: V): Set[(V, E)]
}

// Oriented graph
def trainGraph: Graph[String, Int] = new Graph[String, Int] {
  def vertices: Set[String] = Set("Paris", "Lyon", "Bordeaux")
  def neighbours(vertex : String): Set[(String, Int)] = vertex match {
    case "Paris" => Set(("Lyon", 450), ("Bordeaux", 300))
    case "Lyon" => Set(("Bordeaux", 200))
    case "Bordeaux" => Set.empty
    case _ => Set.empty
  }
}

// Non-oriented graph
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

def BFS[V,E](G: Graph[V,E], v:V): Set[V] = {
  val visited = Set.empty[V]
  @tailrec
  def bfsHelper(visited: Set[V], queue: List[V]) : Set[V] = queue match 
    case Nil => visited
    case head :: tail => 
      if (visited.contains(head)) {
        bfsHelper(visited, tail)
      } else {
        val neighboursVertices = G.neighbours(head).map(_._1) 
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










  

