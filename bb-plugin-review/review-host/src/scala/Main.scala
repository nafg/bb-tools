package review

import upickle.default.{read, write}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

private given ExecutionContext = scala.scalajs.concurrent.JSExecutionContext.queue

/** The plugin's part on each machine, which does there what [[Calls]] says. */
@JSExportTopLevel("entry")
val entry: js.Any =
  def on[I, O](call: Call[I, O])(work: (I, js.Dynamic) => Future[O]): (String, js.Any) =
    call.name -> js.Any.fromFunction2 { (input: js.Dynamic, context: js.Dynamic) =>
      Future.unit
        .flatMap(_ => work(read(input.json.asInstanceOf[String])(using call.input), context))
        .map(result => js.Dynamic.literal("json" -> write(result)(using call.output)))
        .toJSPromise
    }
  def program(context: js.Dynamic) = BuildProgram(s"${context.experimental_paths.dataDir}/build-program")

  js.Dynamic.literal(
    "contract"             -> Calls.contract,
    "experimental_signals" -> Calls.signals,
    "handlers" -> js.Dictionary(
      on(Calls.run)((r, context) =>
        Programs.run(r.program, r.args, context.signal, r.stdin, r.env).map(ran => Calls.Finished(ran.code, Packed(ran.out), ran.err))
      ),
      on(Calls.countUnlanded)((checkouts, context) => Unlanded.count(checkouts, Programs.here(context.signal))),
      on(Calls.ask)((question, context) => ModelPrograms.ask(question, context.signal)),
      on(Calls.checkOut)((wanted, context) => SideCheckout.at(wanted, Programs.here(context.signal))),
      on(Calls.removeCheckout)((which, context) => SideCheckout.remove(which, Programs.here(context.signal))),
      on(Calls.neededOfBuildProgram)((files, context) => Future.successful(program(context).needed(files))),
      on(Calls.saveOfBuildProgram)((file, context) => Future.successful(program(context).save(file))),
      on(Calls.readSettings)((from, context) => BuildProgram.readSettings(from, context.signal)),
      on(Calls.compile)((build, context) =>
        program(context).compile(build.folder, context.signal) { progress =>
          val _ = context.experimental_emitSignal(Calls.progressSignal, js.Dynamic.literal("json" -> write(Calls.BuildProgress(build.id, progress))))
        }
      )
    )
  )
