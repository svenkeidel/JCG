import Action.PrecisionRecall

import java.nio.file.{Files, Path, Paths}
import scopt.OParser

import scala.util.matching.compat.Regex

enum Action:
    case ComputeCallGraph
    case MeasureTime
    case MeasureMemory
    case Assess
    case Size
    case PrecisionRecall
    case ConvertDynamicCallGraphToCSV
    case DynamicStackTraces

enum ComparisonScope:
    case All
    case Package

case class CommandlineOptions(
                                 action:          Action            = Action.ComputeCallGraph,
                                 projectsDir:     Path              = Paths.get("."),
                                 outputDirectory:   Path              = Paths.get("."),
                                 adapters:        List[TestAdapter] = List.empty,
                                 projects:        Seq[String]       = Seq.empty,
                                 projectFilter:   Regex             = Regex(".*"),
                                 algorithmFilter: Regex             = Regex(".*"),
                                 timeout:         Int               = -1,
                                 compress:        Boolean           = false,
                                 debug:           Boolean           = false,
                                 language:        String            = "",
                                 analyzeJdk:      Boolean           = false,
                                 analysisArgs:    String            = "",
                                 warmupRuns:      Int               = 0,
                                 measurementRuns: Int               = 1,
                                 onTheFlyIR:      Boolean           = false,

                                 overwriteResult:           Boolean = false,
                                 truthCallGraphsDirectory:  Path    = Paths.get("."),
                                 comparisonName:            String  = "",
                                 comparisonScope: ComparisonScope   = ComparisonScope.All,
                                 reachableMethodsInclude:   Regex   = Regex(".*"),
                                 edgesInclude:              Regex   = Regex(".* -> .*"),
                                 reachableMethodsExclude:   Regex   = Regex("(?!)"), // default matches nothing
                                 edgesExclude:              Regex   = Regex("(?!)"), // default matches nothing
                                 withCallSiteLineNumber:    Boolean = false,
                                 falsePositiveClosureSize:  Boolean = false,
                                 falseNegativeClosureSize:  Boolean = false,

                                 searchedMethods:      List[Method] = List()
) {
    val JRE_LOCATIONS_FILE = "jre.conf"
    val SERIALIZATION_FILE_NAME = "cg.json.gz"
    val EVALUATION_RESULT_FILE_NAME = "evaluation-result.tsv"
}

object CommandlineParser {
    val ALL_JAVA_ADAPTERS: List[JavaTestAdapter] = List(DoopAdapter, OpalJCGAdatper, SturdyJCGAdapter, SootJCGAdapter, SootUpJCGAdapter, /*SenecaJCGAdapter,*/ TaieJCGAdapter, WalaJCGAdapter, ValueCG_JCG_Adapter)
    val ALL_JS_ADAPTERS: List[JSTestAdapter] = List(JSCallGraphAdapter, Code2flowCallGraphAdapter, TAJSJCGAdapter, JellyCallGraphAdapter)
    val ALL_PY_ADAPTERS: List[PyTestAdapter] = List(PyCGAdapter, PyanAdapter, Code2flowPyCallGraphAdapter, JarvisCallGraphAdapter)
    private val ALL_ADAPTERS: List[TestAdapter] = List(DynamicJCGAdapter) ++ ALL_JS_ADAPTERS ++ ALL_JAVA_ADAPTERS ++ ALL_PY_ADAPTERS

    val builder = OParser.builder[CommandlineOptions]
    val parser = {
        import builder._
        OParser.sequence(
            programName("Java Call Graph Tests"),
            head("JCG", "0.5.0"),

            opt[String]("projects-directory")
                .action((dir, c) => c.copy(projectsDir = Paths.get(dir)))
                .text("Defines the directory with the configuration files of the projects.")
                .required().maxOccurs(1)
                .validate { dir =>
                    val path = Paths.get(dir)
                    if (Files.exists(path) && Files.isDirectory(path)) success
                    else failure(s"Value ${path.toAbsolutePath} must exist and must be a directory.")
                }
                .validate { dir =>
                    val path = Paths.get(dir)
                    if (FileOperations.hasFilesDeep(path.toFile, ".conf", ".js", ".py")) success
                    else failure(s"${path.toAbsolutePath} does not contain *.conf, *.js or *.py files")
                },
            opt[Seq[String]]("projects")
                .action((projects, c) => c.copy(projects = projects))
                .text("A comma-separated list of projects to process.")
                .valueName("<projects>")
                .maxOccurs(1).optional(),

            opt[String]("project")
                .action((regex, c) => c.copy(projectFilter = Regex(regex)))
                .text("Defines a regex-based filter for the input project's name. If applied only projects matching the <regex> will be processed.")
                .valueName("regex")
                .maxOccurs(1).optional(),

            opt[Path]("output-directory")
                .action { (dir, c) => c.copy(outputDirectory = dir) }
                .text("Defines the directory where call graphs, time measurements, and memory measurements are written to.")
                .required().maxOccurs(1),

            opt[String]("algorithm")
                .action((regex, c) => c.copy(algorithmFilter = Regex(regex)))
                .text("Defines a regex-based filter for the adapters call-graph algorithms names. (e.g. filter only for RTAs)")
                .valueName("regex")
                .maxOccurs(1).optional(),

            opt[String]("adapter")
                .action { (adapterName, c) =>
                    ALL_ADAPTERS.find(_.frameworkName.toLowerCase == adapterName.toLowerCase) match {
                        case Some(adapter) => c.copy(adapters = adapter :: c.adapters)
                        case None => c
                    }
                }
                .text("Run the pipeline for a selecton of adapters. (e.g., the <OPAL> to run the OPAL's algorithms)")
                .valueName("adapter")
                .optional()
                .validate(adapterName =>
                    if(! ALL_ADAPTERS.exists(_.frameworkName.toLowerCase == adapterName.toLowerCase))
                        failure(s"Adapter $adapterName not registered in ${ALL_ADAPTERS.map(adapter => adapter.frameworkName)}")
                    else
                        success
                )
                .unbounded(),

            opt[String]("language")
                .action((lang, c) => c.copy(language = lang))
                .text("provide the language of the projects")
                .valueName("language")
                .required(),

            opt[Unit]("debug")
                .action((_, c) => c.copy(debug = true))
                .hidden()
                .optional(),

            cmd("compute-callgraph")
                .action((_,c) => c.copy(action = Action.ComputeCallGraph))
                .text("run call graph analyses on projects")
                .children(
                    opt[Unit]("overwrite-result")
                        .action((_, c) => c.copy(overwriteResult = true))
                        .maxOccurs(1).optional(),
                    opt[String]("analysis-args")
                        .action((args, c) => c.copy(analysisArgs = args))
                        .text("additional arguments passed to the call graph analyses")
                        .valueName("args"),
                    opt[String]("timeout")
                        .action((t, c) => c.copy(timeout = Integer.valueOf(t)))
                        .valueName("timeout")
                        .maxOccurs(1).optional(),
                    opt[Unit]("compress")
                        .action((_, c) => c.copy(compress = true))
                        .text("Compress call graphs")
                        .optional(),
                    opt[Unit]("analyze-jdk")
                        .action((_,c) => c.copy(analyzeJdk = true))
                ),

            cmd("measure-time")
                .action((_,c) => c.copy(action = Action.MeasureTime))
                .text("run call graph analyses on projects")
                .children(
                    opt[Unit]("overwrite-result")
                        .action((_, c) => c.copy(overwriteResult = true))
                        .maxOccurs(1).optional(),
                    opt[Unit]("on-the-fly-ir")
                        .action((n, c) => c.copy(onTheFlyIR = true))
                        .maxOccurs(1).optional(),
                    opt[String]("analysis-args")
                        .action((args, c) => c.copy(analysisArgs = args))
                        .text("additional arguments passed to the call graph analyses")
                        .valueName("args"),
                    opt[String]("warmup-runs")
                        .action((n, c) => c.copy(warmupRuns = Integer.valueOf(n)))
                        .valueName("n")
                        .maxOccurs(1).optional(),
                    opt[String]("measurement-runs")
                        .action((n, c) => c.copy(measurementRuns = Integer.valueOf(n)))
                        .valueName("n")
                        .maxOccurs(1).optional(),
                    opt[String]("timeout")
                        .action((t, c) => c.copy(timeout = Integer.valueOf(t)))
                        .valueName("timeout")
                        .maxOccurs(1).optional(),
                    opt[Unit]("analyze-jdk")
                        .action((_,c) => c.copy(analyzeJdk = true))
                ),

            cmd("measure-memory")
                .action((_,c) => c.copy(action = Action.MeasureMemory))
                .text("run call graph analyses on projects")
                .children(
                    opt[Unit]("overwrite-result")
                        .action((_, c) => c.copy(overwriteResult = true))
                        .maxOccurs(1).optional(),
                    opt[Unit]("on-the-fly-ir")
                        .action((n, c) => c.copy(onTheFlyIR = true))
                        .maxOccurs(1).optional(),
                    opt[String]("analysis-args")
                        .action((args, c) => c.copy(analysisArgs = args))
                        .text("additional arguments passed to the call graph analyses")
                        .valueName("args"),
                    opt[String]("timeout")
                        .action((t, c) => c.copy(timeout = Integer.valueOf(t)))
                        .valueName("timeout")
                        .maxOccurs(1).optional(),
                    opt[Unit]("analyze-jdk")
                        .action((_,c) => c.copy(analyzeJdk = true))
                ),


            cmd("convert-dynamic-callgraph-to-csv")
                .action((_,c) => c.copy(
                    action = Action.ConvertDynamicCallGraphToCSV,
                    adapters = List(DynamicJCGAdapter),
                    algorithmFilter = Regex("Dynamic")
                ))
                .text("converts dynamic call graph to CSV format."),

            cmd("dynamic-stack-traces")
                .action((_,c) => c.copy(
                    action = Action.DynamicStackTraces,
                    adapters = List(DynamicJCGAdapter),
                    algorithmFilter = Regex("Dynamic")
                ))
                .text("returns all stack traces that end in the given method.")
                .children(
                    opt[String]("method")
                        .action((methodString, c) => c.copy(searchedMethods = Method.fromString(methodString) +: c.searchedMethods))
                        .validate { methodString =>
                            try { Method.fromString(methodString); success }
                            catch { case exc: Exception => failure(s"Cannot parse method $methodString.") }
                        }
                        .required()
                ),

            cmd("assess")
                .action((_,c) => c.copy(action = Action.Assess))
                .text("Assess soundness and precision of call graph analyses")
                .children(
                    opt[String]("comparison-name")
                        .action((comparison, c) => c.copy(comparisonName = comparison))
                        .text("Name for the call-graph measurement. The name is appended to the json file name that contains the assessment.")
                        .maxOccurs(1)
                        .required()
                ),

            cmd("size")
                .action((_,c) => c.copy(action = Action.Size))
                .text("Computes the number of reachable methods in a call graph"),

            cmd("precision-recall")
                .action((_,c) => c.copy(action = Action.PrecisionRecall))
                .text("Computes precision and recall with respect to an expected call graph.")
                .children(
                    opt[String]("truth-callgraph-directory")
                        .action((truthCallGraphDirectory, c) => c.copy(truthCallGraphsDirectory = Paths.get(truthCallGraphDirectory)))
                        .text("Directory that contains the truth call graphs used for computing precision and recall")
                        .maxOccurs(1)
                        .required(),
                    opt[String]("comparison-name")
                        .action((comparison, c) => c.copy(comparisonName = comparison))
                        .text("Name for the precision/recall measurement. The name is appended to the json file name that contains the precision/recall numbers.")
                        .maxOccurs(1)
                        .required(),
                    opt[String]("comparison-scope")
                        .action((scope, c) =>
                            c.copy(comparisonScope = scope.toLowerCase match {
                                case "all" => ComparisonScope.All
                                case "package" => ComparisonScope.Package
                            })
                        )
                        .valueName("(all|package)")
                        .text("Scope on which reachable methods and call graph edges are compared. If scope is 'package', " +
                            "then the regular expression 'compare_package' from the project specification file is used to define the scope.")
                        .maxOccurs(1)
                        .optional()
                        .validate(scope =>
                            val validScopes = Set("all", "package")
                            if(validScopes.contains(scope.toLowerCase))
                                success
                            else
                                failure(s"scope $scope not a valid scope. Scope must be one of $validScopes")
                        ),
                    opt[String]("reachable-methods-include")
                        .action((reachableMethodsInclude, c) => c.copy(reachableMethodsInclude = Regex(reachableMethodsInclude)))
                        .text("Regular expression that includes reachable methods before measuring precision and recall. A reachable method is included if and only if it matches the include expression and does not match the exclude expression.")
                        .valueName("regex")
                        .maxOccurs(1)
                        .optional(),
                    opt[String]("edge-include")
                        .action((edgeInclude, c) => c.copy(edgesInclude = Regex(edgeInclude)))
                        .text("Regular expression that includes edges before measuring edge precision and edge recall. An edge \"CallerMethod -> TargetMethod\" is included if and only if it the include expression and does not match the exclude expression.")
                        .valueName("regex")
                        .maxOccurs(1)
                        .optional(),
                    opt[String]("reachable-methods-exclude")
                        .action((reachableMethodsExclude, c) => c.copy(reachableMethodsExclude = Regex(reachableMethodsExclude)))
                        .text("Regular expression that excludes the reachable methods before measuring precision and recall. A reachable method is excluded if it matches the regular expression.")
                        .valueName("regex")
                        .maxOccurs(1)
                        .optional(),
                    opt[String]("edge-exclude")
                        .action((edgeExclude, c) => c.copy(edgesExclude = Regex(edgeExclude)))
                        .text("Regular expression that excludes the edges before measuring edge precision and edge recall. An edge \"CallerMethod -> TargetMethod\" is excluded if it matches the regular expression.")
                        .valueName("regex")
                        .maxOccurs(1)
                        .optional(),
                    opt[Unit]("false-positive-closure-size")
                      .action((_, c) => c.copy(falsePositiveClosureSize = true))
                      .text("compute size of false-positive")
                      .maxOccurs(1)
                      .optional(),
                    opt[Unit]("false-negative-closure-size")
                      .action((_, c) => c.copy(falseNegativeClosureSize = true))
                      .text("")
                      .maxOccurs(1)
                      .optional()
                ),

            checkConfig(c =>
                // check if adapters match language
                if (c.adapters.map(_.language.toLowerCase).forall(_ == c.language.toLowerCase)) success
                else failure("The given adapters do not match the language of the projects.")
            )
        )
    }

    def parseConfig(args: Array[String]): CommandlineOptions = {
        OParser.parse(parser, args, CommandlineOptions()) match {
            case Some(config) =>
                // If no adapter is specified, all adapters of specified language are used
                if (config.adapters.isEmpty) {
                    val adapters = ALL_ADAPTERS.filter(adapter =>
                        adapter.language.toLowerCase == config.language.toLowerCase &&
                        !adapter.isInstanceOf[DynamicJCGAdapter.type]
                    )
                    config.copy(adapters = adapters)
                } else {
                    config
                }
            case _ => throw IllegalArgumentException(s"Cannot parse commandline options: ${args.mkString(" ")}")
        }

    }

}