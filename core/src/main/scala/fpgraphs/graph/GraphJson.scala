package fpgraphs.graph

import zio.json.*

// DTO
final case class GraphData[A](
  directed: Boolean,
  vertices: List[A],
  edges: List[Edge[A]]
)

object GraphData:
  given graphDataEncoder[A](using JsonEncoder[A]): JsonEncoder[GraphData[A]] =
    DeriveJsonEncoder.gen[GraphData[A]]

  given graphDataDecoder[A](using JsonDecoder[A]): JsonDecoder[GraphData[A]] =
    DeriveJsonDecoder.gen[GraphData[A]]

end GraphData

object GraphJson:

  def toData[A](graph: Graph[A]): GraphData[A] =
    GraphData(graph.isDirected, graph.vertices.toList, graph.edges.toList)

  def fromData[A](data: GraphData[A]): Graph[A] =
    val vs = data.vertices.toSet
    val es = data.edges.toSet
    if data.directed then DirectedGraph.from(vs, es)
    else UndirectedGraph.from(vs, es)

  def encode[A](graph: Graph[A])(using JsonEncoder[A]): String =
    toData(graph).toJson

  def encodePretty[A](graph: Graph[A])(using JsonEncoder[A]): String =
    toData(graph).toJsonPretty

  def decode[A](json: String)(using JsonDecoder[A]): Either[String, Graph[A]] =
    json.fromJson[GraphData[A]].map(fromData)

end GraphJson