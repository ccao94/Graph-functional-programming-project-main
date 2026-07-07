package fpgraphs.graph

trait Graph[A]:

  // true for a directed graph, false for an undirected graph
  def isDirected: Boolean

  // All vertices in the graph (including isolated vertices)
  def vertices: Set[A]

  // All edges. For an undirected graph, each edge appears only once (canonical representation)
  def edges: Set[Edge[A]]

  def neighbors(v: A): Set[Edge[A]]

  // Vertices adjacent to `v` (convenient shortcut for BFS/DFS)
  def adjacent(v: A): Set[A] = neighbors(v).map(_.to)

  def addVertex(v: A): Graph[A]
  def removeVertex(v: A): Graph[A]

  def addEdge(edge: Edge[A]): Graph[A]
  def removeEdge(edge: Edge[A]): Graph[A]

  final def successors: A => List[(A, Double)] =
    v => neighbors(v).toList.map(e => (e.to, e.weight))

  def removeEdgesBetween(from: A, to: A): Graph[A] =
  neighbors(from).filter(_.to == to).foldLeft(this)(_.removeEdge(_))

end Graph