package software.kes.scaletta.internal.library.standard.services

import software.kes.scaletta.api.FunctionImpl.objectResultWithContext
import software.kes.scaletta.api._
import software.kes.scaletta.internal.library.standard.CommonParameterNames
import software.kes.scaletta.internal.runtime.CoreTypes

object ConsoleOps {
  lazy val module: ScalettaModule[Unit] =
    ScalettaModule.withPureHint(value = false) {
      ScalettaModule.methodsOnly(register)
    }

  private def register(registry: MethodRegistry): Unit = {
    val staticScaletta = ReceiverType.Static(Packages.scaletta)

    val printMethod = MethodName(staticScaletta, Name("print"))
    registry.addMethod(
      printMethod,
      Vector(FormalParameter.any(CommonParameterNames.x)),
      CoreTypes.UnitT,
      objectResultWithContext { (env, args) =>
        env.platformServices.console.print(args.read(0))
        scala.runtime.BoxedUnit.UNIT
      }
    )

    val printlnOverloads = registry.overloadRegistryFor(MethodName(staticScaletta, Name("println")))
    printlnOverloads.addOverload(
      Vector.empty,
      CoreTypes.UnitT,
      objectResultWithContext { (env, _) =>
        env.platformServices.console.println("")
        scala.runtime.BoxedUnit.UNIT
      }
    )
    printlnOverloads.addOverload(
      Vector(FormalParameter.any(CommonParameterNames.x)),
      CoreTypes.UnitT,
      objectResultWithContext { (env, args) =>
        env.platformServices.console.println(args.read(0))
        scala.runtime.BoxedUnit.UNIT
      }
    )
  }
}
