package fpgraphs.graph

import zio.json.*

/** Serialisable snapshot of a graph. */
case class GraphData[A](
  directed: Boolean,
  vertices: List[A],
  edges: List[Edge[A]]
)

object GraphData:

end GraphData

object GraphJson:
  def encode[A](graph: Graph[A]): String = ???
  
  def decode[A](json: String): Either[String, Graph[A]] = ???
end GraphJson