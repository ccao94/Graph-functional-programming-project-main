package fpgraphs.graph

final case class DirectedGraph[A](
  private val adjacency: Map[A, Set[Edge[A]]]
) extends Graph[A]:

  val isDirected: Boolean = true

  def vertices: Set[A] = adjacency.keySet

  def edges: Set[Edge[A]] = adjacency.values.flatten.toSet

  def neighbors(v: A): Set[Edge[A]] = adjacency.getOrElse(v, Set.empty)

  def addVertex(v: A): DirectedGraph[A] =
    if adjacency.contains(v) then this
    else DirectedGraph(adjacency + (v -> Set.empty))

  def removeVertex(v: A): DirectedGraph[A] =
    // Remove the key v, then remove all INCOMING edges pointing to v.
    val withoutV = adjacency - v
    val cleaned  = withoutV.view.mapValues(_.filterNot(_.to == v)).toMap
    DirectedGraph(cleaned)

  def addEdge(edge: Edge[A]): DirectedGraph[A] =
    // Ensure both endpoints exist, then add the edge
    // to the outgoing list of `edge.from`.
    val g0   = addVertex(edge.from).addVertex(edge.to)
    val outs = g0.adjacency.getOrElse(edge.from, Set.empty) + edge
    DirectedGraph(g0.adjacency + (edge.from -> outs))

  def removeEdge(edge: Edge[A]): DirectedGraph[A] =
    adjacency.get(edge.from) match
      case None       => this
      case Some(outs) =>
        DirectedGraph(adjacency + (edge.from -> (outs - edge)))

end DirectedGraph

object DirectedGraph:

  def empty[A]: DirectedGraph[A] = DirectedGraph(Map.empty)

  // Constructs a directed graph from a set of vertices and edges
  def from[A](vertices: Set[A], edges: Set[Edge[A]]): DirectedGraph[A] =
    val withVertices = vertices.foldLeft(empty[A])(_.addVertex(_))
    edges.foldLeft(withVertices)(_.addEdge(_))

  // Ergonomic variant using lists.
  def of[A](vertices: List[A], edges: List[Edge[A]]): DirectedGraph[A] =
    from(vertices.toSet, edges.toSet)

end DirectedGraph