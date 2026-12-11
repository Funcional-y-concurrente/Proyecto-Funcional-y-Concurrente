import ArbolSufijos._
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._


//ReconstCadenas
println("=== Iniciando pruebas visuales de Reconstrucción de Cadenas ===")

// Función auxiliar para construir el oráculo a partir de la cadena secreta
def crearOraculo(secreta: Seq[Char]): Oraculo = {
  (subcadena: Seq[Char]) => secreta.containsSlice(subcadena)
}

// -------------------------------------------------------------------------
// Prueba 1: Cadena corta (n = 4, potencia de 2) -> "acgt"
// -------------------------------------------------------------------------
val secreta1 = Seq('a', 'c', 'g', 't')
val o1 = crearOraculo(secreta1)

println("\n--- Pruebas Cadena Corta: 'acgt' (n = 4) ---")
println(s"1. Ingenuo:         ${reconstruirCadenaIngenuo(4, o1).mkString} (Debe ser acgt)")
println(s"2. Mejorado:        ${reconstruirCadenaMejorado(4, o1).mkString} (Debe ser acgt)")
println(s"3. Turbo:           ${reconstruirCadenaTurbo(4, o1).mkString} (Debe ser acgt)")
println(s"4. Turbo Mejorada:  ${reconstruirCadenaTurboMejorada(4, o1).mkString} (Debe ser acgt)")
println(s"5. Turbo Acelerada: ${reconstruirCadenaTurboAcelerada(4, o1).mkString} (Debe ser acgt)")

// -------------------------------------------------------------------------
// Prueba 2: Caracteres repetidos (n = 4) -> "aaaa" y "tata"
// -------------------------------------------------------------------------
val secreta2 = Seq('a', 'a', 'a', 'a')
val o2 = crearOraculo(secreta2)

val secreta3 = Seq('t', 'a', 't', 'a')
val o3 = crearOraculo(secreta3)

println("\n--- Pruebas Caracteres Repetidos: 'aaaa' y 'tata' ---")
println(s"6.  Ingenuo ('aaaa'):         ${reconstruirCadenaIngenuo(4, o2).mkString} (Debe ser aaaa)")
println(s"7.  Turbo ('aaaa'):           ${reconstruirCadenaTurbo(4, o2).mkString} (Debe ser aaaa)")
println(s"8.  Turbo Acelerada ('aaaa'): ${reconstruirCadenaTurboAcelerada(4, o2).mkString} (Debe ser aaaa)")
println(s"9.  Mejorado ('tata'):        ${reconstruirCadenaMejorado(4, o3).mkString} (Debe ser tata)")
println(s"10. Turbo Mejorada ('tata'):  ${reconstruirCadenaTurboMejorada(4, o3).mkString} (Debe ser tata)")
println(s"11. Turbo Acelerada ('tata'): ${reconstruirCadenaTurboAcelerada(4, o3).mkString} (Debe ser tata)")

// -------------------------------------------------------------------------
// Prueba 3: Cadena de longitud 8 (n = 8, potencia de 2) -> "gattaca" + "g"
// -------------------------------------------------------------------------
val secreta4 = Seq('g', 'a', 't', 't', 'a', 'c', 'a', 'g')
val o4 = crearOraculo(secreta4)

println("\n--- Pruebas Cadena Mediana: 'gattacag' (n = 8) ---")
println(s"12. Mejorado:        ${reconstruirCadenaMejorado(8, o4).mkString} (Debe ser gattacag)")
println(s"13. Turbo:           ${reconstruirCadenaTurbo(8, o4).mkString} (Debe ser gattacag)")
println(s"14. Turbo Mejorada:  ${reconstruirCadenaTurboMejorada(8, o4).mkString} (Debe ser gattacag)")
println(s"15. Turbo Acelerada: ${reconstruirCadenaTurboAcelerada(8, o4).mkString} (Debe ser gattacag)")

// -------------------------------------------------------------------------
// Prueba 4: Escalabilidad (n = 16, potencia de 2) -> Omitimos Ingenuo por tiempo
// -------------------------------------------------------------------------
val secreta5 = "acgtacgtacgtacgt".toSeq
val o5 = crearOraculo(secreta5)

println("\n--- Pruebas Escalabilidad: 'acgtacgtacgtacgt' (n = 16) ---")
println(s"16. Mejorado:        ${reconstruirCadenaMejorado(16, o5).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"17. Turbo:           ${reconstruirCadenaTurbo(16, o5).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"18. Turbo Mejorada:  ${reconstruirCadenaTurboMejorada(16, o5).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"19. Turbo Acelerada: ${reconstruirCadenaTurboAcelerada(16, o5).mkString} (Debe ser acgtacgtacgtacgt)")

// -------------------------------------------------------------------------
// Prueba 5: Casos límite (n = 1)
// -------------------------------------------------------------------------
val secreta6 = Seq('c')
val o6 = crearOraculo(secreta6)

println("\n--- Pruebas Caso Límite: 'c' (n = 1) ---")
println(s"20. Ingenuo (n=1):         ${reconstruirCadenaIngenuo(1, o6).mkString} (Debe ser c)")
println(s"21. Mejorado (n=1):        ${reconstruirCadenaMejorado(1, o6).mkString} (Debe ser c)")
println(s"22. Turbo (n=1):           ${reconstruirCadenaTurbo(1, o6).mkString} (Debe ser c)")
println(s"23. Turbo Mejorada (n=1):  ${reconstruirCadenaTurboMejorada(1, o6).mkString} (Debe ser c)")
println(s"24. Turbo Acelerada (n=1): ${reconstruirCadenaTurboAcelerada(1, o6).mkString} (Debe ser c)")

println("\n=== Fin de las pruebas ===")


//ReconstCadenasPar

println("\n=== Iniciando pruebas visuales de Reconstrucción de Cadenas (PARALELO) ===")

// Nota: Reutilizamos 'crearOraculo', 'o1' ("acgt"), 'o2' ("aaaa"), 'o3' ("tata") del bloque anterior

// -------------------------------------------------------------------------
// Prueba P1: Paralelismo en 4 bloques (umbral = 1) vs Secuencial (umbral = 1000)
// -------------------------------------------------------------------------
println("\n--- Pruebas Paralelismo 4 Bloques (umbral = 1) con 'acgt' (n = 4) ---")
println(s"P1. IngenuoPar (umbral=1):         ${reconstruirCadenaIngenuoPar(1)(4, o1).mkString} (Debe ser acgt)")
println(s"P2. MejoradoPar (umbral=1):        ${reconstruirCadenaMejoradoPar(1)(4, o1).mkString} (Debe ser acgt)")
println(s"P3. TurboPar (umbral=1):           ${reconstruirCadenaTurboPar(1)(4, o1).mkString} (Debe ser acgt)")
println(s"P4. TurboMejoradaPar (umbral=1):   ${reconstruirCadenaTurboMejoradaPar(1)(4, o1).mkString} (Debe ser acgt)")
println(s"P5. TurboAceleradaPar (umbral=1):  ${reconstruirCadenaTurboAceleradaPar(1)(4, o1).mkString} (Debe ser acgt)")

println("\n--- Pruebas Rama 2 Bloques (umbral = 4) y Secuencial (umbral = 1000) ---")
println(s"P6. TurboPar (umbral=4 -> 2 bloques):         ${reconstruirCadenaTurboPar(4)(4, o1).mkString} (Debe ser acgt)")
println(s"P7. TurboMejoradaPar (umbral=4 -> 2 bloques): ${reconstruirCadenaTurboMejoradaPar(4)(4, o1).mkString} (Debe ser acgt)")
println(s"P8. TurboPar (umbral=1000 -> secuencial):     ${reconstruirCadenaTurboPar(1000)(4, o1).mkString} (Debe ser acgt)")
println(s"P9. TurboMejoradaPar (umbral=1000 -> sec.):   ${reconstruirCadenaTurboMejoradaPar(1000)(4, o1).mkString} (Debe ser acgt)")

// -------------------------------------------------------------------------
// Prueba P2: Prefijos solapados y repetidos ('aaaa' y 'tata' ya creados arriba)
// -------------------------------------------------------------------------
println("\n--- Pruebas Prefijos Solapados y Repetidos ('aaaa' y 'tata') ---")
println(s"P10. TurboPar ('aaaa'):         ${reconstruirCadenaTurboPar(1)(4, o2).mkString} (Debe ser aaaa)")
println(s"P11. TurboMejoradaPar ('aaaa'): ${reconstruirCadenaTurboMejoradaPar(1)(4, o2).mkString} (Debe ser aaaa)")
println(s"P12. TurboPar ('tata'):         ${reconstruirCadenaTurboPar(1)(4, o3).mkString} (Debe ser tata)")
println(s"P13. TurboMejoradaPar ('tata'): ${reconstruirCadenaTurboMejoradaPar(1)(4, o3).mkString} (Debe ser tata)")

// -------------------------------------------------------------------------
// Prueba P3: Escalabilidad en paralelo (n = 16 y n = 32)
// -------------------------------------------------------------------------
val secretaPar16 = "acgtacgtacgtacgt".toSeq
val oPar16 = crearOraculo(secretaPar16)

val secretaPar32 = "cgatcgatcgatcgatcgatcgatcgatcgat".toSeq
val oPar32 = crearOraculo(secretaPar32)

println("\n--- Pruebas Escalabilidad Paralela (n = 16, n = 32) ---")
println(s"P14. MejoradoPar (n=16):        ${reconstruirCadenaMejoradoPar(4)(16, oPar16).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"P15. TurboPar (n=16):           ${reconstruirCadenaTurboPar(2)(16, oPar16).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"P16. TurboMejoradaPar (n=16):   ${reconstruirCadenaTurboMejoradaPar(2)(16, oPar16).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"P17. TurboAceleradaPar (n=16):  ${reconstruirCadenaTurboAceleradaPar(2)(16, oPar16).mkString} (Debe ser acgtacgtacgtacgt)")
println(s"P18. TurboMejoradaPar (n=32):   ${reconstruirCadenaTurboMejoradaPar(2)(32, oPar32).mkString} (Debe ser cgatcgatcgatcgatcgatcgatcgatcgat)")
println(s"P19. TurboAceleradaPar (n=32):  ${reconstruirCadenaTurboAceleradaPar(2)(32, oPar32).mkString} (Debe ser cgatcgatcgatcgatcgatcgatcgatcgat)")

// -------------------------------------------------------------------------
// Prueba P4: Caso límite n = 1 (reutilizamos 'o6' de arriba) y Excepciones
// -------------------------------------------------------------------------
println("\n--- Pruebas Caso Base n = 1 y Validaciones ---")
println(s"P20. TurboPar (n=1):         ${reconstruirCadenaTurboPar(1)(1, o6).mkString} (Debe ser c)")
println(s"P21. TurboMejoradaPar (n=1): ${reconstruirCadenaTurboMejoradaPar(1)(1, o6).mkString} (Debe ser c)")

val rechazaNoPotenciaPar = try {
  reconstruirCadenaTurboPar(2)(5, o1)
  false
} catch {
  case _: IllegalArgumentException => true
}
println(s"P22. TurboPar rechaza n=5 (IllegalArgumentException): $rechazaNoPotenciaPar (Debe ser true)")

val rechazaNoPotenciaMejPar = try {
  reconstruirCadenaTurboMejoradaPar(2)(5, o1)
  false
} catch {
  case _: IllegalArgumentException => true
}
println(s"P23. TurboMejoradaPar rechaza n=5 (IllegalArgumentException): $rechazaNoPotenciaMejPar (Debe ser true)")

val oraculoVacioPar: Oraculo = _ => false
val rechazaOraculoVacioPar = try {
  reconstruirCadenaTurboPar(2)(4, oraculoVacioPar)
  false
} catch {
  case _: IllegalStateException => true
}
println(s"P24. TurboPar lanza IllegalStateException con oráculo vacío: $rechazaOraculoVacioPar (Debe ser true)")

println("\n=== Fin de las pruebas paralelas ===")


// ArbolSufijos
println("=== Iniciando pruebas visuales del Árbol de Sufijos ===")

// CORRECCIÓN 1: Usar 'Trie' en lugar de 'Nodo' para las variables
var t1: Trie = Nodo('\u0000', false, List())
t1 = adicionar(Seq('h', 'o', 'l', 'a'), t1)

val res1 = pertenece(Seq('h', 'o', 'l', 'a'), t1)
println(s"1. Pertenece 'hola': $res1 (Debe ser true)")

val res2 = pertenece(Seq('h', 'o'), t1)
println(s"2. Pertenece 'ho': $res2 (Debe ser false)")

// Prueba 2: Prefijos compartidos
var t2: Trie = Nodo('\u0000', false, List())
t2 = adicionar(Seq('p', 'e'), t2)
t2 = adicionar(Seq('p', 'e', 'r', 'r', 'o'), t2)
t2 = adicionar(Seq('c', 'a', 's', 'a'), t2)

println(s"3. Pertenece 'pe': ${pertenece(Seq('p', 'e'), t2)} (Debe ser true)")
println(s"4. Pertenece 'perro': ${pertenece(Seq('p', 'e', 'r', 'r', 'o'), t2)} (Debe ser true)")
println(s"5. Pertenece 'pelo': ${pertenece(Seq('p', 'e', 'l', 'o'), t2)} (Debe ser false)")

// Prueba 3: Árbol de Sufijos (Ejemplo ACAC)
val ss1 = Seq(Seq('A', 'C', 'A', 'C'))
val trieSufijos1 = arbolDeSufijos(ss1)

println("\n--- Pruebas Árbol de Sufijos (ACAC) ---")
// Nota: Si sigue fallando ACAC, es porque la raíz no está buscando bien.
// Verifiquemos la estructura imprimiendo los hijos de la raíz
println(s"Estructura raíz: ${trieSufijos1}")

println(s"6. Sufijo 'ACAC': ${pertenece(Seq('A', 'C', 'A', 'C'), trieSufijos1)} (Debe ser true)")
println(s"7. Sufijo 'CAC': ${pertenece(Seq('C', 'A', 'C'), trieSufijos1)} (Debe ser true)")
println(s"8. Sufijo 'AC': ${pertenece(Seq('A', 'C'), trieSufijos1)} (Debe ser true)")
println(s"9. Sufijo 'C': ${pertenece(Seq('C'), trieSufijos1)} (Debe ser true)")
println(s"10. NO sufijo 'A': ${pertenece(Seq('A'), trieSufijos1)} (Debe ser false)")

// Prueba 4: Árbol de Sufijos Múltiple
val ss2 = Seq(Seq('A', 'C', 'A', 'C'), Seq('C', 'A', 'C', 'T'))
val trieSufijos2 = arbolDeSufijos(ss2)

println("\n--- Pruebas Árbol de Sufijos (ACAC y CACT) ---")
println(s"11. Sufijo 'CACT': ${pertenece(Seq('C', 'A', 'C', 'T'), trieSufijos2)} (Debe ser true)")
println(s"12. Sufijo 'ACT': ${pertenece(Seq('A', 'C', 'T'), trieSufijos2)} (Debe ser true)")
println(s"13. Sufijo 'CT': ${pertenece(Seq('C', 'T'), trieSufijos2)} (Debe ser true)")
println(s"14. Sufijo 'T': ${pertenece(Seq('T'), trieSufijos2)} (Debe ser true)")

println("\n=== Fin de las pruebas ===")