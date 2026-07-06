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
g.successors("A")    // List((B,1.0), (C,4.0)) — pratique pour les algos

// 2) Sérialisation JSON aller-retour
val json    = GraphJson.encodePretty(g)
println(json)
val decoded = GraphJson.decode[String](json)

// 3) Export GraphViz
println(g.toDot)

// 4) Graphe non orienté
val u = UndirectedGraph.of(List("X", "Y", "Z"), List(Edge("X", "Y", 3.0)))
u.adjacent("Y")      // Set(X)
println(u.toDot)
