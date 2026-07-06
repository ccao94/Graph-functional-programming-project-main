package fpgraphs.graph

import zio.json.*

final case class Edge[A](from: A, to: A, weight: Double)

object Edge:

  given edgeEncoder[A](using JsonEncoder[A]): JsonEncoder[Edge[A]] =
    DeriveJsonEncoder.gen[Edge[A]]

  given edgeDecoder[A](using JsonDecoder[A]): JsonDecoder[Edge[A]] =
    DeriveJsonDecoder.gen[Edge[A]]