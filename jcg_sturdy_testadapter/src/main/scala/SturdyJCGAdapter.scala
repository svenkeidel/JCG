import org.opalj.br.analyses.Project
import sturdy.language.bytecode.callgraph.{CallGraphAnalysis, JcgCallGraph}

import java.io.File
import java.net.URL
import java.nio.file.Path
import scala.collection.immutable.ArraySeq
import scala.collection.mutable

/**
 * A [[JavaTestAdapter]] for the abstract interpreter of JVM bytecode of Sturdy
 * (https://github.com/svenkeidel/sturdy.scala, module sturdy-jvm-bytecode).
 *
 * The call graph is the one of `sturdy.language.bytecode.callgraph.CallGraphAnalysis`: the abstract interpreter
 * analyzes the `main` method of the main class with an argument array of unknown length (its elements are unknown
 * non-null strings), and every invocation of a method by the analysis at an instruction is an edge. The classes of
 * the target and of the class path are analyzed; the JDK is library code, for which the analysis uses its models of
 * JDK methods (it is never analyzed, also not with --analyze-jdk). The analysis runs in rounds until its global heap
 * is stable. It stops after the timeout of the system property `sturdy.timeout` or of the environment variable
 * `STURDY_TIMEOUT` (in seconds, default 600, no limit if <= 0); the call graph of an analysis that does not finish
 * contains the edges of all rounds that it ran.
 *
 * Sturdy is loaded from the local maven repository: publish it with `sbt sturdy_jvm_bytecode/publishM2` in Sturdy.
 */
object SturdyJCGAdapter extends JavaTestAdapter {

    val possibleAlgorithms: Array[String] = Array[String]("AbstractInterpreter")

    val frameworkName: String = "Sturdy"

    def timeoutSeconds: Int =
        sys.props.get("sturdy.timeout").orElse(sys.env.get("STURDY_TIMEOUT")).map(_.toInt).getOrElse(600)

    case class SturdyConfiguration(
        target: String,
        mainClass: String,
        classPath: Array[String],
        jdkPath: Path,
        var project: Project[URL] = null
    )

    override type Configuration = SturdyConfiguration

    override def configure[A](
        algorithm: String,
        target: String,
        mainClass: String,
        classPath: Array[String],
        javaVersion: Int,
        jdkPath: Path,
        analyzeJDK: Boolean
    )(actionWithConfiguration: Configuration => A): A =
        if (mainClass eq null)
            throw IllegalArgumentException("Sturdy analyzes programs from their main method: the project needs a main class")
        actionWithConfiguration(SturdyConfiguration(target, mainClass, classPath, jdkPath))

    override def parseClassFilesAndGenerateIR(configuration: Configuration): Unit =
        val jdk = CallGraphAnalysis.readClassFiles(CallGraphAnalysis.jdkFiles(configuration.jdkPath.toFile))
        val jars = (configuration.target +: configuration.classPath.toSeq).map(File(_))
        configuration.project = CallGraphAnalysis.loadProject(jars, jdk)

    override type CallGraph = CallGraphAnalysis.Result[CallGraphAnalysis.Instance]

    override def computeCallGraph(configuration: Configuration): CallGraph =
        val main = CallGraphAnalysis.mainMethod(configuration.project, configuration.mainClass)
        val result = CallGraphAnalysis.analyzeMain(configuration.project, main, timeoutSeconds, CallGraphAnalysis.Instance(_, _))
        println(s"Sturdy: ${result.status} after ${result.millis} ms${result.instance.map(i => s": ${i.outcome}").getOrElse("")}")
        result

    override def computeCallGraphWithOnTheFlyIR(configuration: Configuration): CallGraph =
        parseClassFilesAndGenerateIR(configuration)
        computeCallGraph(configuration)

    override def callGraphToJCG(configuration: Configuration, sturdyCallGraph: CallGraph): mutable.Map[Method, mutable.Map[CallSite, mutable.Set[CallTarget]]] =
        val callGraph = mutable.Map.empty[Method, mutable.Map[CallSite, mutable.Set[CallTarget]]]

        for (edge <- JcgCallGraph.toJcg(sturdyCallGraph.edges)) {
            val callSite = CallSite(
                callType = CallType(edge.callType),
                declaredTarget = toJCG(edge.declaredTarget),
                line = edge.line,
                pc = Some(edge.pc)
            )
            val callSiteMap = callGraph.getOrElseUpdate(toJCG(edge.caller), mutable.Map.empty)
            val targets = callSiteMap.getOrElseUpdate(callSite, mutable.Set.empty)
            targets += CallTarget(toJCG(edge.target))
        }

        callGraph

    private def toJCG(method: JcgCallGraph.JcgMethod): Method =
        Method(
            name = method.name,
            declaringClass = method.declaringClass,
            returnType = method.returnType,
            parameterTypes = ArraySeq.from(method.parameterTypes)
        )
}
