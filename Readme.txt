PROYECTO FINAL - RECONSTRUCCION DE CADENAS (PRC)
Fundamentos de Programacion Funcional y Concurrente - EISC, Universidad del Valle
Diciembre 2026

INTEGRANTES
- Sanchez Navarro Juan David
- Hinestroza Cantillo Joan Lorenzo
- Perdomo Paya Jorge Angel
- Patino Quinayas Lissete Johana

CONTENIDO DE LA ENTREGA
- Informe (PDF)                    Informe del proyecto.
- Readme.txt                       Este archivo.
- build.sbt                        Configuracion del proyecto (Scala 3.3.4, colecciones
                                   paralelas, ScalaMeter y munit).
- project/build.properties         Version de sbt.

src/main/scala/
- common/package.scala             Paquete provisto por el curso (parallel, task).
- Oraculo/package.scala            Paquete provisto por el curso (alfabeto, tipo Oraculo,
                                   crearOraculo).
- ArbolSufijos/package.scala       Trie (Trie, Nodo, Hoja) y las funciones pertenece,
                                   adicionar y arbolDeSufijos.
- ReconstCadenas/package.scala     Versiones secuenciales: reconstruirCadenaIngenuo,
                                   reconstruirCadenaMejorado, reconstruirCadenaTurbo,
                                   reconstruirCadenaTurboMejorada y
                                   reconstruirCadenaTurboAcelerada.
- ReconstCadenasPar/package.scala  Versiones paralelas de las anteriores (sufijo Par),
                                   que reciben el parametro umbral.
- Benchmark.scala                  Mediciones de tiempo con ScalaMeter (version secuencial
                                   vs paralela) para distintas longitudes y umbrales.
- Pruebas.worksheet.sc             Hoja de trabajo con ejemplos generales de uso.
- PruebasLoteC.worksheet.sc        Pruebas de TurboMejorada y TurboAcelerada y sus
                                   versiones paralelas.

src/test/scala/
- CasosPrueba.scala                Cadenas de prueba compartidas por las suites.
- IngenuoMejoradoTest.scala        Pruebas de Ingenuo y Mejorado (y sus versiones Par).
- TurboTest.scala                  Pruebas de Turbo y TurboPar.
- ArbolSufijosTest.scala           Pruebas de pertenece, adicionar y arbolDeSufijos.

REQUISITOS
- JDK 17 o superior.
- sbt 1.10.x.

INSTRUCCIONES DE EJECUCION (desde la carpeta raiz del proyecto)
1. Compilar:
     sbt compile
2. Ejecutar todas las pruebas:
     sbt test
   Ejecutar una suite especifica, por ejemplo:
     sbt "testOnly ArbolSufijosTest"
3. Ejecutar las mediciones de desempeno:
     sbt "runMain Benchmark"
   Solo las mediciones de TurboMejorada y TurboAcelerada:
     sbt "runMain Benchmark lote-c"
4. Uso interactivo:
     sbt console
     scala> import Oraculo._, ReconstCadenas._, ReconstCadenasPar._
     scala> val sec = Seq('g','a','a','t','c','c','a','g','a','t')
     scala> val or = crearOraculo(1)(sec)
     scala> reconstruirCadenaTurboAcelerada(sec.length, or)
     scala> reconstruirCadenaTurboAceleradaPar(4)(sec.length, or)
5. Las hojas de trabajo (.worksheet.sc) se abren en IntelliJ IDEA o en VS Code con
   Metals y se evaluan al guardar.
