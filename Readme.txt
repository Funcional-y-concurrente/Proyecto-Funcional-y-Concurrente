PROYECTO: RECONSTRUCCIÓN DE CADENAS (PRC)
==========================================

Curso: Fundamentos de Programación Funcional y Concurrente
Periodo: 2026-2
Profesor: Juan Francisco Díaz Frías
Integrantes: 
-Juan Fernando Duque - 2610342
-Emanuel Leal Arce - 2635039
-Andrés Sarasti -2610325
-Juan Sebastian Valencia - 2439803

ARCHIVOS
========
En src/main/scala, cada paquete contiene su archivo package.scala:
- ArbolSufijos: Trie, Nodo, Hoja y operaciones de pertenencia e insercion.
- Oraculo: alfabeto, tipo Oraculo y crearOraculo proporcionados por el curso.
- common: herramientas de paralelismo task y parallel proporcionadas.
- ReconstCadenas: las cinco soluciones secuenciales.
- ReconstCadenasPar: las cinco versiones paralelas.

PruebasTurbo.sc: worksheet de Turbo y Turbo Mejorada, con mediciones.
PruebasTurboAcelerada.sc: worksheet con aserciones para Turbo Acelerada y su
version paralela; usa casos pequenos y no escribe archivos de resultados.
src/test/scala/Pruebas.sc: worksheet de pruebas del arbol de sufijos.
build.sbt y project/build.properties: version de sbt, Scala y dependencias.
project.scala: configuracion alternativa para Scala CLI.
Readme.txt: descripcion de archivos e instrucciones de ejecucion.
La entrega se completa con el informe PDF y se empaqueta con los apellidos
de los autores, como indica el enunciado.

EJECUCION
=========
Usar JDK 21 y sbt desde la carpeta que contiene build.sbt. El proyecto configura
Scala 3.9.0, scala-parallel-collections 1.3.0 y scalameter-core 0.21.
Para compilar: sbt compile
Para abrir la consola con los paquetes cargados: sbt console

Ejemplo en la consola:
  import Oraculo._
  import ReconstCadenas._
  import ReconstCadenasPar._
  val s = List('a', 'c', 'g', 't')
  val o = crearOraculo(0)(s)
  reconstruirCadenaTurboAcelerada(s.length, o)
  reconstruirCadenaTurboAceleradaPar(8)(s.length, o)

Para los worksheets, importar el proyecto sbt en IntelliJ con soporte Scala,
abrir el archivo .sc y ejecutarlo como Scala Worksheet usando el modulo del
proyecto. sbt test no ejecuta automaticamente estos worksheets.
PruebasTurboAcelerada.sc comprueba longitudes 1 a 64 que son potencias de dos;
no verifica la meta general de rendimiento hasta 4096.

Para ejecutar en otro proyecto se necesitan los cinco paquetes fuente y las
dependencias indicadas. No se necesitan target/, project/target/, caches del
IDE ni resultados locales: son archivos generados, no fuentes de la entrega.
