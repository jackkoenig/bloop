package bloop

import bloop.cli.{CommonOptions, ExitStatus}
import bloop.engine.{ExecutionContext, NoPool}
import bloop.logging.RecordingLogger
import bloop.util.TestUtil
import bloop.util.TestProject
import scala.collection.mutable
import scala.concurrent.Promise
import ch.epfl.scala.{bsp => scalabsp}
import monix.eval.Task
import bloop.cli.BspProtocol

object ClassesDirLifecycleSpec extends bloop.bsp.BspBaseSuite {

  override val protocol = BspProtocol.Tcp

  // Regression test for the race where a downstream compile picks up an emptied
  // dependency classes dir after it was rotated and scheduled for deletion.
  // Unignore when the server-side pin/unpin + delete-on-zero fix is applied.
  test("downstream compile does not see emptied dependency classes dir") {
    TestUtil.withinWorkspace { workspace =>
      object Sources {
        val `A.scala` =
          """/A.scala
            |package a
            |object Lib { val x = 1 }
            |""".stripMargin
        val `B.scala` =
          """/B.scala
            |package b
            |import a.Lib
            |object Use { val y = Lib.x }
            |""".stripMargin
        val `A2.scala` =
          """/A.scala
            |package a
            |object Lib { val x = 2 } // change to force rotate classes dir
            |""".stripMargin
      }

      val logger = new RecordingLogger(ansiCodesSupported = false)
      val `A` = TestProject(workspace, "a", List(Sources.`A.scala`))
      val `B` = TestProject(workspace, "b", List(Sources.`B.scala`), List(`A`))
      val configDir = TestProject.populateWorkspace(workspace, List(`A`, `B`))

      // Initial compile of A to establish a previous successful classes dir
      val tstate = loadState(workspace, List(`A`, `B`), logger)
      val compiledA = tstate.compile(`A`)
      assertExitStatus(compiledA, ExitStatus.Ok)

      // Use BSP harness to orchestrate concurrency. We want B to start compiling first
      // (so it computes inputs referencing A's last successful classes dir), and only then
      // we mutate A and kick a concurrent CLI compile of A that rotates/deletes that dir.
      val compileStartPromises = new mutable.HashMap[scalabsp.BuildTargetIdentifier, Promise[Unit]]()
      val startedB = Promise[Unit]()
      compileStartPromises.put(`B`.bspId, startedB)

      loadBspState(workspace, List(`A`, `B`), logger, compileStartPromises = Some(compileStartPromises)) { bspState =>
        // Run the scenario a few times to maximize the chance of hitting the race.
        (1 to 3).foreach { i =>
          // Ensure the next rotation has a content change: alternate A.scala contents
          val nextASource = if (i % 2 == 1) Sources.`A2.scala` else Sources.`A.scala`

          val startedBIter = Promise[Unit]()
          compileStartPromises.put(`B`.bspId, startedBIter)

          // Start BSP compile of B (does NOT recompile A yet; A is up-to-date from the initial compile)
          val compileB = bspState.compileHandle(`B`)

          // As soon as B's compile starts, mutate A and launch a concurrent CLI compile of A.
          val _ = Task.fromFuture(startedBIter.future).flatMap { _ =>
            Task.eval {
              writeFile(`A`.srcFor("A.scala"), nextASource)
              val args = Array("compile", "a", "--config-dir", configDir.syntax)
              val action = Cli.parse(args, CommonOptions.default)
              Cli.run(action, NoPool)
            }.executeAsync
          }.runAsync(ExecutionContext.ioScheduler)

          // Await B result; on buggy server this can fail with "not a member of package"
          val resultB = waitInSeconds(compileB, 30)(logger.writeToFile(s"classes-dir-race-$i"))
          assert(resultB.status == ExitStatus.Ok)
        }
      }
    }
  }
}