package fpgraphs.graph

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DirectedGraphSpec extends AnyFlatSpec with Matchers:

  "A DirectedGraph" should "expose its vertices, including isolated ones" in {
    val g = DirectedGraph.of(List("A", "B", "C"), List(Edge("A", "B", 1.0)))
    g.vertices shouldBe Set("A", "B", "C")
  }

  it should "add an edge and create missing endpoints" in {
    val g = DirectedGraph.empty[String].addEdge(Edge("A", "B", 2.0))
    g.vertices shouldBe Set("A", "B")
    g.edges shouldBe Set(Edge("A", "B", 2.0))
  }

  it should "return only OUTGOING edges as neighbors" in {
    val g = DirectedGraph.of(
      List("A", "B"),
      List(Edge("A", "B", 1.0), Edge("B", "A", 3.0))
    )
    g.neighbors("A") shouldBe Set(Edge("A", "B", 1.0))
    g.adjacent("A") shouldBe Set("B")
  }

  it should "remove an edge without removing its endpoints" in {
    val g = DirectedGraph.of(List("A", "B"), List(Edge("A", "B", 1.0)))
      .removeEdge(Edge("A", "B", 1.0))
    g.edges shouldBe empty
    g.vertices shouldBe Set("A", "B")
  }

  it should "remove a vertex and its incident edges (in and out)" in {
    val g = DirectedGraph.of(
      List("A", "B", "C"),
      List(Edge("A", "B", 1.0), Edge("B", "C", 1.0), Edge("C", "B", 1.0))
    ).removeVertex("B")
    g.vertices shouldBe Set("A", "C")
    g.edges shouldBe empty
  }

  it should "be immutable: operations return a new graph" in {
    val g0 = DirectedGraph.of(List("A", "B"), List(Edge("A", "B", 1.0)))
    val g1 = g0.addEdge(Edge("A", "B", 9.0))
    g0.edges shouldBe Set(Edge("A", "B", 1.0)) // g0 inchangé
    g1.edges should contain(Edge("A", "B", 9.0))
  }

end DirectedGraphSpec
