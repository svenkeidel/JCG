import sbt.Keys.libraryDependencies
import sbtassembly.AssemblyPlugin.autoImport.ShadeRule

ThisBuild / javacOptions ++= Seq("-encoding", "utf8", "-parameters")

ThisBuild / excludeDependencies += "org.scala-lang.modules" % "scala-xml_2.13"

ThisBuild / Compile / packageDoc / publishArtifact := false

lazy val commonSettings = Seq(
    scalaVersion := "3.7.3",
    organization := "de.opal-project",
    homepage := Some(url("https://bitbucket.org/delors/jcg")),
    licenses := Seq("BSD-2-Clause" -> url("http://opensource.org/licenses/BSD-2-Clause")),
//    resolvers += Resolver.sonatypeCentralSnapshots,
    version := "1.0",
    publishMavenStyle := true,
    publishTo := MavenPublishing.publishTo(isSnapshot.value),
    pomExtra := MavenPublishing.pomNodeSeq(),
)

val opalVersion = "7.0.1-SNAPSHOT"
val sturdyVersion = "0.1"
val sootUpVersion = "3.0.2-SNAPSHOT"
val playJsonVersion = "3.0.6"
val fasterXmlJacksonVersion = "2.21.2"
val commonsIoVersion = "2.14.0"

lazy val jcg_annotations = project.settings(
    commonSettings,
    name := "JCG Annotations",
    assembly / aggregate := false
)

lazy val jcg_data_format = project.settings(
    commonSettings,
    name := "JCG Data Format",
    assembly / aggregate := false,
    libraryDependencies += "org.playframework" %% "play-json" % playJsonVersion,
    libraryDependencies += ("io.get-coursier" %% "coursier" % "2.1.8").cross(CrossVersion.for3Use2_13),
    libraryDependencies += ("io.get-coursier" %% "coursier-cache" % "2.1.8").cross(CrossVersion.for3Use2_13),
    libraryDependencies += "com.fasterxml.jackson.module" %% "jackson-module-scala" % fasterXmlJacksonVersion,
    libraryDependencies += "org.ow2.asm" % "asm" % "9.11.1",
    libraryDependencies += "org.ow2.asm" % "asm-tree" % "9.11.1"
)

lazy val jcg_testcases = project.settings(
    commonSettings,
    name := "JCG Test Cases",
    libraryDependencies += "commons-io" % "commons-io" % commonsIoVersion,
    assembly / aggregate := false,
    compileOrder := CompileOrder.Mixed
).dependsOn(jcg_annotations, jcg_data_format)

lazy val jcg_annotation_matcher = project.settings(
    commonSettings,
    name := "JCG Annotation Matcher",
    libraryDependencies += "de.opal-project" %% "bytecode-representation" % opalVersion,
    libraryDependencies += "org.scala-lang.modules" %% "scala-xml" % "2.4.0",
    assembly / aggregate := false
).dependsOn(jcg_annotations, jcg_testadapter_commons)

lazy val jcg_wala_testadapter = project.settings(
    commonSettings,
    name := "JCG WALA Test Adapter",
    resolvers += Resolver.sonatypeCentralSnapshots,
    libraryDependencies += "com.ibm.wala" % "com.ibm.wala.core" % "1.7.1",
    libraryDependencies += "com.ibm.wala" % "com.ibm.wala.util" % "1.7.1",
    libraryDependencies += "com.ibm.wala" % "com.ibm.wala.shrike" % "1.7.1",
    libraryDependencies += "org.playframework" %% "play-json" % playJsonVersion,
    libraryDependencies += "com.fasterxml.jackson.module" %% "jackson-module-scala" % fasterXmlJacksonVersion,
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

//lazy val jcg_seneca_testadapter = project.settings(
//    commonSettings,
//    name := "JCG Seneca Test Adapter",
//    libraryDependencies += "edu.rit.se.design" % "seneca" % "1.0",
//    assembly / aggregate := false,
//    publishArtifact := false
//).dependsOn(jcg_testadapter_commons, jcg_wala_testadapter)

lazy val jcg_soot_testadapter = project.settings(
    commonSettings,
    name := "JCG Soot Test Adapter",
    externalResolvers := Seq(
        Resolver.defaultLocal,
        ("soot snapshot" at "https://ssebuild.sit.fraunhofer.de/nexus/repository/maven-mixed").withAllowInsecureProtocol(true),
        "Google Maven" at "https://maven.google.com/"
    ),

    libraryDependencies += ("org.soot-oss" % "soot" % "4.8.0-20260904.055152-160"),
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_sootup_testadapter = project.settings(
    commonSettings,
    name := "JCG SootUp Test Adapter",
    libraryDependencies += "org.soot-oss" % "sootup.core" % sootUpVersion,
    libraryDependencies += "org.soot-oss" % "sootup.java.core" % sootUpVersion,
    libraryDependencies += "org.soot-oss" % "sootup.java.bytecode.frontend" % sootUpVersion,
    libraryDependencies += "org.soot-oss" % "sootup.jimple.frontend" % sootUpVersion,
    libraryDependencies += "org.soot-oss" % "sootup.callgraph" % sootUpVersion,
    libraryDependencies += "org.soot-oss" % "sootup.qilin" % sootUpVersion,
    libraryDependencies += "org.playframework" %% "play-json" % playJsonVersion,
    libraryDependencies += "org.slf4j" % "slf4j-simple" % "2.0.13",
    libraryDependencies += "org.jspecify" % "jspecify" % "1.0.0",
    resolvers += Resolver.mavenLocal,
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_opal_testadapter = project.settings(
    commonSettings,
    name := "JCG OPAL Test Adapter",
    libraryDependencies += "de.opal-project" %% "three-address-code" % opalVersion,
    libraryDependencies += "org.playframework" %% "play-json" % playJsonVersion,
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(
    jcg_annotation_matcher, // TODO
    jcg_testadapter_commons
)

// Sturdy is loaded from the local maven repository (~/.m2/repository): run `sbt sturdy_jvm_bytecode/publishM2` in
// Sturdy (https://github.com/svenkeidel/sturdy.scala). It depends on the same version of OPAL as JCG.
lazy val jcg_sturdy_testadapter = project.settings(
    commonSettings,
    name := "JCG Sturdy Test Adapter",
    resolvers += Resolver.mavenLocal,
    libraryDependencies += "de.uni-mainz.informatik.pl" %% "sturdy_jvm_bytecode" % sturdyVersion,
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_doop_testadapter = project.settings(
    commonSettings,
    name := "JCG DOOP Test Adapter",
    libraryDependencies += "org.clyze" % "doop" % "4.25.0",
    libraryDependencies += "org.playframework" %% "play-json" % playJsonVersion,
    libraryDependencies += "commons-io" % "commons-io" % commonsIoVersion,
    resolvers += Resolver.mavenLocal,
    resolvers += "jitpack" at "https://jitpack.io",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(
    jcg_annotation_matcher, // TODO
    jcg_testadapter_commons
)

lazy val jcg_tai_e_testadapter = project.settings(
    commonSettings,
    name := "JCG Tai-E Test Adapter",
    libraryDependencies += "net.pascal-lab" % "tai-e" % "0.5.5-SNAPSHOT" exclude("org.soot-oss", "soot"),
    libraryDependencies += "commons-io" % "commons-io" % commonsIoVersion,
    resolvers += Resolver.mavenLocal,
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons, jcg_annotations)

lazy val jcg_valuecg_testadapter = project.settings(
    commonSettings,
    name := "JCG ValueCG Test Adapter",
    libraryDependencies += "commons-io" % "commons-io" % commonsIoVersion,
    libraryDependencies += "com.google.code.gson" % "gson" % "2.14.0",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons, jcg_annotations)

lazy val jcg_js_callgraph_testadapter = project.settings(
    commonSettings,
    name := "JCG js-callgraph Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_jelly_testadapter = project.settings(
    commonSettings,
    name := "JCG Jelly Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_tajs_testadapter = project.settings(
    commonSettings,
    name := "JCG TAJS Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_code2flow_js_testadapter = project.settings(
    commonSettings,
    name := "JCG Code2Flow JS Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_code2flow_py_testadapter = project.settings(
    commonSettings,
    name := "JCG Code2Flow Python Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
    ).dependsOn(jcg_testadapter_commons)

lazy val jcg_pycg_testadapter = project.settings(
    commonSettings,
    name := "JCG PyCG Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_pyan_testadapter = project.settings(
    commonSettings,
    name := "JCG Pyan Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_jarvis_testadapter = project.settings(
    commonSettings,
    name := "JCG Jarvis Test Adapter",
    assembly / aggregate := false,
    publishArtifact := false
).dependsOn(jcg_testadapter_commons)

lazy val jcg_dynamic_testadapter = project.settings(
    commonSettings,
    name := "JCG Dynamic Test Adapter",
    libraryDependencies += "de.opal-project" %% "bytecode-representation" % opalVersion,
    assembly / aggregate := false,
    publishArtifact := false,
    Compile / compile := (Compile / compile).dependsOn(buildJVMTIAgent).value
).dependsOn(jcg_testadapter_commons,jcg_opal_testadapter)

lazy val buildJVMTIAgent = taskKey[Unit]("Build the JVMTI Agent")

jcg_dynamic_testadapter / buildJVMTIAgent := {
    import sys.process._
    Process("make -C jcg_dynamic_testadapter/src/main/resources/", None, "JAVA_HOME" -> System.getProperty("java.home")).!
}

lazy val jcg_testadapter_commons = project.settings(
    commonSettings,
    name := "JCG Test Adapter Commons",
    assembly / aggregate := false,
    libraryDependencies += "tools.profiler" % "async-profiler" % "4.5",
    libraryDependencies += "org.openjdk.jmc" % "flightrecorder" % "9.1.2",
    libraryDependencies += "com.lihaoyi" %% "upickle" % "3.1.0"
).dependsOn(jcg_data_format)

lazy val jcg_evaluation = project.settings(
    commonSettings,
    name := "JCG Evaluation",
    resolvers += Resolver.mavenLocal,
    libraryDependencies += "org.apache.commons" % "commons-math3" % "3.6.1",
    publishArtifact := false,
).dependsOn(
    jcg_testcases,
    jcg_data_format,
    jcg_annotation_matcher,
    jcg_testadapter_commons,
    jcg_wala_testadapter,
    // jcg_seneca_testadapter,
    jcg_soot_testadapter,
    jcg_sootup_testadapter,
    jcg_opal_testadapter,
    jcg_sturdy_testadapter,
    jcg_doop_testadapter,
    jcg_tai_e_testadapter,
    jcg_valuecg_testadapter,
    jcg_js_callgraph_testadapter,
    jcg_jelly_testadapter,
    jcg_tajs_testadapter,
    jcg_code2flow_js_testadapter,
    jcg_code2flow_py_testadapter,
    jcg_pycg_testadapter,
    jcg_pyan_testadapter,
    jcg_jarvis_testadapter,
    jcg_dynamic_testadapter
)
