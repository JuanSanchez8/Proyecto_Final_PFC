name := "Proyecto_Final_PFC"
version := "0.1"
scalaVersion := "3.3.4"

libraryDependencies ++= Seq(
  "org.scala-lang.modules" %% "scala-parallel-collections" % "1.0.4",
  ("com.storm-enroute" %% "scalameter" % "0.21").cross(CrossVersion.for3Use2_13),
  "org.scalameta" %% "munit" % "1.0.2" % Test
)

fork := true