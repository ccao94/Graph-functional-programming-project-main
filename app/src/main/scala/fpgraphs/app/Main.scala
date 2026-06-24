package fpgraphs.graph

package fpgraphs.graph

package fpgraphs.app

import zio.*

object Main extends ZIOAppDefault:

  def run: ZIO[Any, Throwable, Unit] =
    for
      _ <- Console.printLine("══════════════════════════════════════")
      _ <- Console.printLine("  Functional Graphs — Init...")
      _ <- Console.printLine("══════════════════════════════════════")
    yield ()

end Main