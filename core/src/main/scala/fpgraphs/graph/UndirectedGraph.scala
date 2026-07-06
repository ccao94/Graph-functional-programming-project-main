package fpgraphs.graph

final case class UndirectedGraph[A](
  private val adjacency: Map[A, Set[Edge[A]]]
) extends Graph[A]:

  val isDirected: Boolean = false

  def vertices: Set[A] = adjacency.keySet
  def edges: Set[Edge[A]] =
    adjacency.values.flatten
      .groupBy(e => (Set(e.from, e.to), e.weight))
      .values
      .map(_.head)
      .toSet

  def neighbors(v: A): Set[Edge[A]] = adjacency.getOrElse(v, Set.empty)

  def addVertex(v: A): UndirectedGraph[A] =
    if adjacency.contains(v) then this
    else UndirectedGraph(adjacency + (v -> Set.empty))

  def removeVertex(v: A): UndirectedGraph[A] =
    val withoutV = adjacency - v
    val cleaned  = withoutV.view.mapValues(_.filterNot(e => e.to == v)).toMap
    UndirectedGraph(cleaned)

  def addEdge(edge: Edge[A]): UndirectedGraph[A] =
    val a = edge.from
    val b = edge.to
    val g0    = addVertex(a).addVertex(b)
    val outsA = g0.adjacency.getOrElse(a, Set.empty) + Edge(a, b, edge.weight)
    val outsB = g0.adjacency.getOrElse(b, Set.empty) + Edge(b, a, edge.weight)
    UndirectedGraph(g0.adjacency + (a -> outsA) + (b -> outsB))

  def removeEdge(edge: Edge[A]): UndirectedGraph[A] =
    // Remove the edge from BOTH endpoints, regardless of the provided direction.
    def sameUndirected(e: Edge[A]): Boolean =
      Set(e.from, e.to) == Set(edge.from, edge.to) && e.weight == edge.weight

    val updated = adjacency.map { case (vertex, outs) =>
      vertex -> outs.filterNot(sameUndirected)
    }
    UndirectedGraph(updated)

end UndirectedGraph

object UndirectedGraph:

  def empty[A]: UndirectedGraph[A] = UndirectedGraph(Map.empty)

  def from[A](vertices: Set[A], edges: Set[Edge[A]]): UndirectedGraph[A] =
    val withVertices = vertices.foldLeft(empty[A])(_.addVertex(_))
    edges.foldLeft(withVertices)(_.addEdge(_))

  def of[A](vertices: List[A], edges: List[Edge[A]]): UndirectedGraph[A] =
    from(vertices.toSet, edges.toSet)

end UndirectedGraph