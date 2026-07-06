package fpgraphs.graph

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GraphJsonSpec extends AnyFlatSpec with Matchers:

  "GraphJson" should "round-trip a directed graph (encode then decode)" in {
    val g = DirectedGraph.of(
      List("A", "B", "C"),
      List(Edge("A", "B", 1.0), Edge("B", "C", 2.5))
    )
    val json = GraphJson.encode(g)
    val decoded = GraphJson.decode[String](json)

    decoded.map(_.isDirected) shouldBe Right(true)
    decoded.map(_.vertices) shouldBe Right(g.vertices)
    decoded.map(_.edges) shouldBe Right(g.edges)
  }

  it should "round-trip an undirected graph" in {
    val g = UndirectedGraph.of(List("X", "Y"), List(Edge("X", "Y", 4.0)))
    val decoded = GraphJson.decode[String](GraphJson.encode(g))

    decoded.map(_.isDirected) shouldBe Right(false)
    decoded.map(_.edges.size) shouldBe Right(1)
    decoded.map(_.adjacent("X")) shouldBe Right(Set("Y"))
  }

  it should "work with a custom node type (case class)" in {
    import zio.json.*
    final case class City(name: String) derives JsonEncoder, JsonDecoder

    val g = DirectedGraph.of(
      List(City("Paris"), City("Lyon")),
      List(Edge(City("Paris"), City("Lyon"), 465.0))
    )
    val decoded = GraphJson.decode[City](GraphJson.encode(g))
    decoded.map(_.edges) shouldBe Right(g.edges)
  }

  it should "return a Left on malformed JSON" in {
    GraphJson.decode[String]("{ not json }").isLeft shouldBe true
  }

end GraphJsonSpec
