package fpgraphs.graph

object GraphViz:

  private def quote[A](a: A): String =
    "\"" + a.toString.replace("\"", "\\\"") + "\""

  extension [A](graph: Graph[A])

    def toDot: String =
      val (keyword, connector) =
        if graph.isDirected then ("digraph", "->") else ("graph", "--")

      val nodeLines: String =
        graph.vertices.foldLeft("") { (acc, v) =>
          acc + s"  ${quote(v)};\n"
        }

      val edgeLines: String =
        graph.edges.foldLeft("") { (acc, e) =>
          acc + s"  ${quote(e.from)} $connector ${quote(e.to)} [label=\"${e.weight}\"];\n"
        }

      s"$keyword G {\n" + nodeLines + edgeLines + "}\n"

  end extension

end GraphViz