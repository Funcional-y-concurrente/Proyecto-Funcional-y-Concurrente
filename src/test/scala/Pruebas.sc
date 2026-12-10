import ArbolSufijos._

//PruebasIngenuo

//PruebasMejorado

//PruebasTurbo

//PruebasTurboMejorada

//PruebasTurboAcelerada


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