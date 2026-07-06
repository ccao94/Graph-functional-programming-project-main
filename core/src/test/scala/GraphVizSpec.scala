package fpgraphs.graph

import fpgraphs.graph.GraphViz.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GraphVizSpec extends AnyFlatSpec with Matchers:

  "GraphViz.toDot" should "use digraph and -> for a directed graph" in {
    val dot = DirectedGraph.of(List("A", "B"), List(Edge("A", "B", 1.0))).toDot
    dot should startWith("digraph G {")
    dot should include("\"A\" -> \"B\" [label=\"1.0\"];")
    dot should endWith("}\n")
  }

  it should "use graph and -- for an undirected graph" in {
    val dot = UndirectedGraph.of(List("A", "B"), List(Edge("A", "B", 2.0))).toDot
    dot should startWith("graph G {")
    dot should include("--")
    dot should not include "->"
  }

  it should "list isolated vertices" in {
    val dot = DirectedGraph.of(List("A", "B", "Z"), Nil).toDot
    dot should include("\"Z\";")
  }

end GraphVizSpec
