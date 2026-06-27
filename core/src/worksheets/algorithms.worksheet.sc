import scala.annotation.tailrec

trait Graph[V, E] {
  def vertices: Set[V];
  def neighbours(vertex: V): Set[(V, E)]
}

def trainGraph: Graph[String, Int] = new Graph[String, Int] {
  def vertices: Set[String] = Set("Paris", "Lyon", "Bordeaux")
  def neighbours(vertex : String): Set[(String, Int)] = vertex match {
    case "Paris" => Set(("Lyon", 450), ("Bordeaux", 300))
    case "Lyon" => Set(("Bordeaux", 200))
    case "Bordeaux" => Set.empty
    case _ => Set.empty
  }
}

trainGraph.vertices
trainGraph.neighbours("Paris")
trainGraph.neighbours("Bordeaux")

def DFS[V, E](G: Graph[V, E], v: V) = {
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

DFS(trainGraph, "Paris")







  

