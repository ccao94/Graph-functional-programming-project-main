package fpgraphs.graph

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class UndirectedGraphSpec extends AnyFlatSpec with Matchers:

  "An UndirectedGraph" should "make edges bidirectional in neighbors" in {
    val g = UndirectedGraph.of(List("A", "B"), List(Edge("A", "B", 5.0)))
    g.adjacent("A") shouldBe Set("B")
    g.adjacent("B") shouldBe Set("A")
  }

  it should "orient neighbor edges from the queried vertex" in {
    val g = UndirectedGraph.of(List("A", "B"), List(Edge("A", "B", 5.0)))
    g.neighbors("A") shouldBe Set(Edge("A", "B", 5.0))
    g.neighbors("B") shouldBe Set(Edge("B", "A", 5.0))
  }

  it should "count each undirected edge only once in `edges`" in {
    val g = UndirectedGraph.of(List("A", "B"), List(Edge("A", "B", 5.0)))
    g.edges.size shouldBe 1
  }

  it should "remove an edge regardless of the orientation given" in {
    val g = UndirectedGraph.of(List("A", "B"), List(Edge("A", "B", 5.0)))
      .removeEdge(Edge("B", "A", 5.0)) // sens inversé
    g.edges shouldBe empty
    g.neighbors("A") shouldBe empty
    g.neighbors("B") shouldBe empty
  }

  it should "remove a vertex and all edges touching it" in {
    val g = UndirectedGraph.of(
      List("A", "B", "C"),
      List(Edge("A", "B", 1.0), Edge("B", "C", 2.0))
    ).removeVertex("B")
    g.vertices shouldBe Set("A", "C")
    g.edges shouldBe empty
  }

end UndirectedGraphSpec
