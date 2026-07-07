import fpgraphs.graph.*
import fpgraphs.graph.GraphViz.*

// 1) Petit graphe orienté pondéré pour le test
val g = DirectedGraph.of(
  List("A", "B", "C", "D"),
  List(
    Edge("A", "B", 1.0),
    Edge("A", "C", 4.0),
    Edge("B", "C", 2.0),
    Edge("C", "D", 1.0)
  )
)

g.vertices
g.edges
g.neighbors("A")     // arêtes sortantes de A
g.adjacent("A")      // sommets voisins de A
g.successors("A")    // List((B,1.0), (C,4.0))

// 2) Sérialisation JSON aller-retour
val json    = GraphJson.encodePretty(g)
println(json)
val decoded = GraphJson.decode[String](json)

// 3) Export GraphViz
println(g.toDot)

// 4) Graphe non orienté
val u = UndirectedGraph.of(
  List("X", "Y", "Z"),
  List(Edge("X", "Y", 3.0), Edge("Y", "Z", 2.0))
)

u.adjacent("X")
u.adjacent("Y")
u.neighbors("Y")
u.edges.size

// Vérif suppression même en sens inversé 
u.removeEdge(Edge("Y", "X", 3.0)).adjacent("X")
println(u.toDot)

val gi = DirectedGraph.of(
  List(1, 2, 3),
  List(Edge(1, 2, 5.0), Edge(2, 3, 1.0))
)
gi.successors(1)
println(gi.toDot)

val cyclic = DirectedGraph.of(
  List("A", "B", "C"),
  List(Edge("A", "B", 1.0), Edge("B", "C", 1.0), Edge("C", "A", 1.0))
)
cyclic.successors("A")
println(cyclic.toDot)