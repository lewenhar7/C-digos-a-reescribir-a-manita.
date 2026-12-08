{-
	Nombre del módulo: PracticaRelaciones
	Información de la versión: 2.0 (PracticaRelaciones)
	Autor: Oscar Leonardo Olvera Ruiz.
	Profesor: Ulises Rodríguez Domínguez.
	Ayudante: Amir Gilberto Hidalgo Carrillo.
	Ayudante de laboratorio: Rodrigo Alejandro Sánchez Morales.
	Fecha: Lunes 07 de diciembre del 2026.
	Copyright: © 2026 Oscar Leonardo Olvera Ruiz. Uso académico, Facultad de Ciencias, UNAM.
-}

{-
  ==================
  ¿Cómo ejecutarlo?
  ==================
    runghc PracticaRelaciones.hs       es la demostración de los cuatro ejercicios, con sus pruebas automáticas.

  O bien, se compila. Como el módulo se llama PracticaRelaciones (así lo pide el enunciado) y no Main, hay que indicarle a GHC dónde está main:

    ghc -main-is PracticaRelaciones PracticaRelaciones.hs -o practica5
    ./practica5

  También se puede cargar en el intérprete para probar las funciones a mano:

    ghci PracticaRelaciones.hs
    ghci> cerraduraTransitiva [(1,2), (2,3), (3,4)]
    [(1,2),(2,3),(3,4),(1,3),(2,4),(1,4)]

  El programa imprime los ejemplos del enunciado, las matrices de las relaciones de ejemplo, la tabla de propiedades y de clasificación, las iteraciones de la cerradura transitiva hasta su punto fijo y al final un resumen de las pruebas.
  Los cuatro predicados del ejercicio 02 son una traducción literal de sus definiciones con cuantificadores, y toda función que devuelve una relación la entrega sin pares repetidos (como pide el enunciado).
  Las demostraciones (corrección, terminación y que cada cerradura es la MENOR relación con su propiedad) están en los comentarios de cada ejercicio.
  Las pruebas automáticas sí usan la biblioteca estándar (nub, transpose, la matriz booleana de la relación y el algoritmo de Warshall) como oráculo independiente de las soluciones; no forman parte de ellas.
  Se usa únicamente la biblioteca estándar (base).
-}

-- Defino el módulo con el nombre que pide el enunciado. No le pongo lista de exportación, así que al cargarlo en ghci quedan disponibles todas las funciones (y trae su propio main para ejecutarlo con runghc).
module PracticaRelaciones where

-- Será para las funciones para listas: "intercalate" y "transpose" me sirven para dibujar las matrices de las relaciones lado a lado; "nub" sólo lo uso en las pruebas, como definición de referencia de sinDuplicados (independiente de la mía).
import Data.List (intercalate, nub, transpose)

-- Se usa para forzar la salida de la consola a UTF-8 y evitar que los caracteres especiales (✓, ✗, ∘, ⊆, ∪, Δ, ⁻¹, —) se rompan al imprimir.
import System.IO (hSetEncoding, stdout, utf8)

-- ==========
--  Contexto.
-- ==========
--
--  Una relación binaria R sobre un conjunto finito A es un subconjunto del producto cartesiano: R ⊆ A × A. Escribo x R y en lugar de (x, y) ∈ R.
--
--  Representación (la que pide el enunciado):
--    * Un conjunto finito es una lista sin elementos repetidos: [a].
--    * Una relación es una lista de pares ordenados: Relacion a = [(a, a)].
--  Una lista tiene orden y puede repetir elementos; un conjunto no. Por eso:
--    * Los predicados (ejercicios 02 y 03) sólo preguntan si un par pertenece a la relación (elem), así que su respuesta no depende del orden de la lista ni de que traiga pares repetidos.
--    * Toda función que devuelve una relación (ejercicios 01, 03 y 04) la entrega sin pares repetidos; para eso usa sinDuplicados o union (ejercicio 01).
--    * Dos relaciones son iguales como conjuntos cuando cada una está contenida en la otra (mismoConjunto). Como sólo se pide Eq a (y no Ord a), no se pueden ordenar para compararlas.
--
--  Notación en los comentarios:
--    Δ_A        = {(x, x) : x ∈ A}, la identidad (o diagonal) de A.
--    R⁻¹        = {(y, x) : (x, y) ∈ R}, la relación inversa.
--    R ∘ S      = {(x, z) : ∃y, (x, y) ∈ R ∧ (y, z) ∈ S}, la composición en el orden del enunciado: primero R y luego S.
--    campo(R)   = los elementos que aparecen en algún par de R.
--    |X|        = el número de elementos del conjunto X.
--    (sd.1)     la primera ecuación de sinDuplicados (igual para las demás funciones); a la derecha de cada paso se indica la ecuación o la propiedad que lo justifica.
--    HI         hipótesis de inducción.
--
--  Los cuantificadores de las definiciones se traducen tal cual:
--    * ∀ es "and" sobre una lista por comprensión. Como and [] = True, una propiedad se cumple "por vacuidad" cuando no hay nada que revisar (por ejemplo, la relación vacía es simétrica, antisimétrica y transitiva).
--    * ∃ es un generador más dentro de la comprensión: si no hay ningún testigo y, el par no aparece.
--
--  Las pruebas automáticas revisan TODAS las relaciones sobre conjuntos chicos (las 2^9 = 512 relaciones sobre {1, 2, 3}; en el conteo del ejercicio 03, hasta las 2^16 = 65536 sobre {1, 2, 3, 4}) contra un oráculo independiente: la matriz booleana de la relación (M[x][y] = 1 ⇔ (x, y) ∈ R).
--  Con ella las propiedades se leen en la matriz (diagonal llena, matriz igual a su transpuesta, ...), la composición es el producto booleano de matrices y la cerradura transitiva se calcula con el algoritmo de Warshall, que es un método distinto al de punto fijo.
--  Revisar un número finito de casos no sustituye a la demostración (eso lo hacen los argumentos de los comentarios), pero sí detectaría un error en el código o en alguna cuenta.

-- ========================================================
--  Presentación en pantalla y utilidades para las pruebas.
-- ========================================================

titulo :: String -> IO ()
titulo s = do
  putStrLn ""
  putStrLn (replicate 76 '=')
  putStrLn s
  putStrLn (replicate 76 '=')

rellena :: Int -> String -> String
rellena w s = s ++ replicate (w - length s) ' '

siNo :: Bool -> String
siNo True  = "sí"
siNo False = "no"

-- Muestra "expresión = valor" y marca ✓ si coincide con el resultado que pide el enunciado.
ejemplo :: (Show a, Eq a) => String -> a -> a -> IO Bool
ejemplo expr obtenido esperado = do
  putStrLn ("  " ++ expr)
  putStrLn ("      = " ++ show obtenido
            ++ (if obtenido == esperado then "    ✓" else "    ✗  (se esperaba " ++ show esperado ++ ")"))
  return (obtenido == esperado)

-- Varios ejemplos del mismo tipo. Devuelve True si todos coinciden.
ejemplos :: (Show a, Eq a) => [(String, a, a)] -> IO Bool
ejemplos [] = return True
ejemplos ((expr, obtenido, esperado) : resto) = do
  ok  <- ejemplo expr obtenido esperado
  oks <- ejemplos resto
  return (ok && oks)

-- Imprime cada prueba con ✓ / ✗ y devuelve True si todas pasaron.
verificaTodas :: [(String, Bool)] -> IO Bool
verificaTodas [] = return True
verificaTodas ((mensaje, ok) : resto) = do
  putStrLn ("  " ++ (if ok then "✓ " else "✗ ") ++ mensaje)
  oks <- verificaTodas resto
  return (ok && oks)

-- "P2 simétrica ........ R⁻¹ ⊆ R" (el nombre de la propiedad unido a su enunciado con puntos).
conPuntos :: Int -> String -> String -> String
conPuntos w nombre enunciado = nombre ++ " " ++ replicate (w - length nombre) '.' ++ " " ++ enunciado

estado :: Bool -> String
estado True  = "✓ todas las pruebas pasaron"
estado False = "✗ hay pruebas que fallaron"

-- La matriz de una relación sobre A, dibujada con X = el par está en R y . = no está (renglón x, columna y).
dibujaRelacion :: (Eq a, Show a) => [a] -> Relacion a -> [String]
dibujaRelacion a r = encabezado : [renglon x | x <- a]
  where
    etiquetas  = [show x | x <- a]
    w          = maximum (1 : map length etiquetas)
    celda s    = replicate (w - length s) ' ' ++ s
    encabezado = replicate (w + 1) ' ' ++ unwords (map celda etiquetas)
    renglon x  = celda (show x) ++ " " ++ unwords [celda (if (x, y) `elem` r then "X" else ".") | y <- a]

-- Varias matrices (del mismo conjunto A) una junto a otra, cada una con su título.
ladoALado :: [(String, [String])] -> [String]
ladoALado cols = titulos : cuerpo
  where
    bloques = map snd cols
    anchoB  = maximum (0 : map length (map fst cols ++ concat bloques))
    titulos = intercalate "   " [rellena anchoB t | (t, _) <- cols]
    cuerpo  = [intercalate "   " (map (rellena anchoB) renglon) | renglon <- transpose bloques]

-- Todos los subconjuntos de una lista (2^n).
subconjuntos :: [b] -> [[b]]
subconjuntos []       = [[]]
subconjuntos (p : ps) = [q | s <- subconjuntos ps, q <- [s, p : s]]

-- Todas las relaciones sobre u: los 2^(n²) subconjuntos de u × u.
todasLasRelaciones :: [a] -> [Relacion a]
todasLasRelaciones u = subconjuntos [(x, y) | x <- u, y <- u]

-- Todas las listas de longitud 0, 1, ..., k con elementos del alfabeto (para las pruebas del ejercicio 01).
listasHasta :: [b] -> Int -> [[b]]
listasHasta alfabeto k = [xs | n <- [0 .. k], xs <- listasDeLongitud n]
  where
    listasDeLongitud 0 = [[]]
    listasDeLongitud n = [x : xs | x <- alfabeto, xs <- listasDeLongitud (n - 1)]

-- ¿Todos los elementos de la lista son distintos? (definición directa: compara cada par de posiciones).
todosDistintos :: Eq b => [b] -> Bool
todosDistintos xs = and [x /= y | (i, x) <- zip [0 :: Int ..] xs, (j, y) <- zip [0 ..] xs, i < j]

-- =====================================================================
--  Oráculo: la matriz booleana de una relación (independiente de todo).
-- =====================================================================

type Matriz = [[Bool]]

-- M[i][j] = True ⇔ (u_i, u_j) ∈ R.
matriz :: Eq a => [a] -> Relacion a -> Matriz
matriz u r = [[(x, y) `elem` r | y <- u] | x <- u]

-- Producto booleano: (M · N)[i][j] = OR_k (M[i][k] ∧ N[k][j]).
productoBool :: Matriz -> Matriz -> Matriz
productoBool m n = [[or [p && q | (p, q) <- zip renglon columna] | columna <- transpose n] | renglon <- m]

-- Algoritmo de Warshall: en la etapa k se permite pasar por el k-ésimo elemento.
warshall :: Matriz -> Matriz
warshall m = foldl etapa m indices
  where
    indices   = [0 .. length m - 1]
    etapa w k = [[w !! i !! j || (w !! i !! k && w !! k !! j) | j <- indices] | i <- indices]

reflexivaM, simetricaM, antisimetricaM, transitivaM :: Matriz -> Bool
reflexivaM m     = and [m !! i !! i | i <- [0 .. length m - 1]]
simetricaM m     = m == transpose m
antisimetricaM m = and [not (m !! i !! j && m !! j !! i) | i <- ix, j <- ix, i /= j]
  where
    ix = [0 .. length m - 1]
transitivaM m    = and [not p || q | (rp, rq) <- zip (productoBool m m) m, (p, q) <- zip rp rq]

-- ==========================================
--  01.- Tipos y utilidades de conjuntos.
-- ==========================================
--
--  El tipo:  type Relacion a = [(a, a)]  (un sinónimo: una relación es una lista de pares cuyos dos elementos son del mismo tipo a).
--
--  Especificación: sinDuplicados xs tiene exactamente los mismos elementos que xs, cada uno una sola vez.
--
--  Definición recursiva (sobre la lista):
--    caso base       sinDuplicados []       = []                              (sd.1)
--    caso recursivo  sinDuplicados (x : xs) = sinDuplicados xs     si x ∈ xs  (sd.2)
--                    sinDuplicados (x : xs) = x : sinDuplicados xs si x ∉ xs  (sd.3)
--  Se descarta x cuando vuelve a aparecer más adelante; así, de cada elemento se conserva su ÚLTIMA aparición.
--
--  Notita: con base en el ejemplo del enunciado, sinDuplicados [(1,2), (2,3), (1,2)] = [(2,3), (1,2)], entiendo que se conserva la última aparición de cada elemento (si se conservara la primera, el resultado sería [(1,2), (2,3)]).
--  Por eso la recursión pregunta si x vuelve a aparecer en la cola, y no si ya apareció antes.
--
--  Terminación: la llamada recursiva recibe la cola, que es una lista más corta.
--  Costo: para cada elemento se recorre la cola con elem, así que son a lo más n (n − 1) / 2 comparaciones: O(n²). Como sólo se tiene Eq a (no Ord a), no se puede ordenar la lista para quitar los repetidos más rápido.
--
--  Corrección (inducción sobre la longitud de xs). Hay que ver dos cosas: (a) el resultado tiene los mismos elementos que xs y (b) no repite ninguno.
--    Base: sinDuplicados [] = [] cumple (a) y (b).                                                     (sd.1)
--    Paso: HI: sinDuplicados xs cumple (a) y (b).
--      Si x ∈ xs: los elementos de x : xs son los de xs, y sinDuplicados xs los tiene sin repetir.     (sd.2, HI)
--      Si x ∉ xs: por (a) de la HI, x tampoco está en sinDuplicados xs, así que x : sinDuplicados xs
--                 no repite nada y tiene los elementos de x : xs.                                       (sd.3, HI)
--
--  Traza:
--    sinDuplicados [(1,2), (2,3), (1,2)]
--      = sinDuplicados [(2,3), (1,2)]            (sd.2)   (1,2) vuelve a aparecer: se descarta.
--      = (2,3) : sinDuplicados [(1,2)]           (sd.3)   (2,3) ya no aparece.
--      = (2,3) : (1,2) : sinDuplicados []        (sd.3)
--      = [(2,3), (1,2)]                          (sd.1)
--
--  Utilidades de conjuntos que uso en los ejercicios siguientes (todas devuelven listas sin repetidos):
--    union xs ys          xs ∪ ys: primero los elementos de xs y después los de ys que faltan (así una cerradura conserva los pares de R al principio, en su orden).
--    subconjunto xs ys    xs ⊆ ys.
--    mismoConjunto xs ys  xs ⊆ ys y ys ⊆ xs: la igualdad de conjuntos (no importan ni el orden ni los repetidos).
--    identidad a          Δ_A.
--    inversa r            R⁻¹.
--    campo r              campo(R).
--    esRelacionSobre a r  R ⊆ A × A (que todos los elementos de los pares estén en A).
--
--  Corrección de union: sinDuplicados xs no repite (sd) y tiene los elementos de xs; lo que se agrega son elementos de ys que no están en xs, sin repetir (sd). Así el resultado tiene exactamente los elementos de xs ∪ ys, cada uno una vez.

type Relacion a = [(a, a)]

sinDuplicados :: Eq a => [a] -> [a]
sinDuplicados [] = []
sinDuplicados (x : xs)
  | x `elem` xs = sinDuplicados xs
  | otherwise   = x : sinDuplicados xs

union :: Eq a => [a] -> [a] -> [a]
union xs ys = sinDuplicados xs ++ [y | y <- sinDuplicados ys, y `notElem` xs]

subconjunto :: Eq a => [a] -> [a] -> Bool
subconjunto xs ys = and [x `elem` ys | x <- xs]

mismoConjunto :: Eq a => [a] -> [a] -> Bool
mismoConjunto xs ys = subconjunto xs ys && subconjunto ys xs

identidad :: Eq a => [a] -> Relacion a
identidad a = [(x, x) | x <- sinDuplicados a]

inversa :: Eq a => Relacion a -> Relacion a
inversa r = sinDuplicados [(y, x) | (x, y) <- r]

campo :: Eq a => Relacion a -> [a]
campo r = sinDuplicados (concat [[x, y] | (x, y) <- r])

esRelacionSobre :: Eq a => [a] -> Relacion a -> Bool
esRelacionSobre a r = and [x `elem` a && y `elem` a | (x, y) <- r]

ejercicio01 :: IO Bool
ejercicio01 = do
  titulo "EJERCICIO 01 — Tipos y utilidades de conjuntos"
  putStrLn "  type Relacion a = [(a, a)]"
  putStrLn ""
  e1 <- ejemplo "sinDuplicados [(1,2), (2,3), (1,2)]"
                (sinDuplicados [(1, 2), (2, 3), (1, 2)]) [(2, 3), (1, 2) :: (Int, Int)]
  e2 <- ejemplos
          [ ("sinDuplicados [3, 1, 3, 2, 1]", sinDuplicados [3, 1, 3, 2, 1], [3, 2, 1 :: Int])
          , ("sinDuplicados []",              sinDuplicados [],              [])
          ]
  e3 <- ejemplo "sinDuplicados \"relaciones\"   -- es polimórfica: también quita letras repetidas"
                (sinDuplicados "relaciones") "rlaciones"
  putStrLn ""
  putStrLn "Utilidades de conjuntos (se usan en los ejercicios 02 a 04):"
  e4 <- ejemplos
          [ ("union [(1,2), (2,3)] [(2,3), (3,1), (3,1)]", union [(1, 2), (2, 3)] [(2, 3), (3, 1), (3, 1)], [(1, 2), (2, 3), (3, 1) :: (Int, Int)])
          , ("identidad [1, 2, 3]",                        identidad [1, 2, 3],                           [(1, 1), (2, 2), (3, 3)])
          , ("inversa [(1,2), (2,3), (2,1)]",              inversa [(1, 2), (2, 3), (2, 1)],              [(2, 1), (3, 2), (1, 2)])
          ]
  e5 <- ejemplos
          [ ("campo [(1,2), (2,3)]", campo [(1, 2), (2, 3)], [1, 2, 3 :: Int]) ]
  e6 <- ejemplos
          [ ("mismoConjunto [(1,2), (2,3)] [(2,3), (1,2), (1,2)]", mismoConjunto ([(1, 2), (2, 3)] :: Relacion Int) [(2, 3), (1, 2), (1, 2)], True)
          , ("esRelacionSobre [1, 2] [(1,2), (2,3)]",              esRelacionSobre [1, 2] [(1, 2), (2, 3 :: Int)],                False)
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas (listas sobre {1,2,3} de longitud ≤ 6 y relaciones con pares de {1,2}² de longitud ≤ 5):"
  let listas     = listasHasta [1, 2, 3 :: Int] 6
      relaciones = listasHasta [(x, y) | x <- [1, 2 :: Int], y <- [1, 2]] 5
      cortas     = listasHasta [1, 2, 3 :: Int] 3
  ps <- verificaTodas
    [ ( "sinDuplicados xs = reverse (nub (reverse xs)) en las " ++ show (length listas) ++ " listas (nub conserva la primera aparición)"
      , and [sinDuplicados xs == reverse (nub (reverse xs)) | xs <- listas] )
    , ( "el resultado no repite elementos y tiene los mismos elementos que la entrada"
      , and [todosDistintos ys && and [x `elem` ys | x <- xs] && and [y `elem` xs | y <- ys]
            | xs <- listas, let ys = sinDuplicados xs] )
    , ( "lo mismo con las " ++ show (length relaciones) ++ " listas de pares (relaciones con repetidos)"
      , and [sinDuplicados r == reverse (nub (reverse r)) && todosDistintos (sinDuplicados r) | r <- relaciones] )
    , ( "quitar los repetidos dos veces es lo mismo que una (idempotencia)"
      , and [sinDuplicados (sinDuplicados xs) == sinDuplicados xs | xs <- listas] )
    , ( "union xs ys no repite y tiene exactamente los elementos de xs ∪ ys (" ++ show (length cortas * length cortas) ++ " pares de listas)"
      , and [ todosDistintos u && and [(z `elem` u) == (z `elem` xs || z `elem` ys) | z <- [0 .. 4]]
            | xs <- cortas, ys <- cortas, let u = union xs ys ] )
    , ( "inversa (inversa r) = r como conjuntos, y campo r tiene a todos los elementos de los pares"
      , and [ mismoConjunto (inversa (inversa r)) r && esRelacionSobre (campo r) r && todosDistintos (campo r)
            | r <- relaciones ] )
    ]
  return (and [e1, e2, e3, e4, e5, e6, ps])

-- ===========================================
--  02.- Propiedades de relaciones binarias.
-- ===========================================
--
--  Cada predicado es la traducción literal de su definición (∀ → and sobre una lista por comprensión):
--
--  i. Reflexividad: ∀x ∈ A, (x, x) ∈ R.
--       esReflexiva a r = and [(x, x) ∈ r | x <- a]                                (refl)
--     Es la única de las cuatro que necesita al conjunto A: con sólo los pares no se puede saber si falta algún (x, x) de un elemento x ∈ A que no aparece en ningún par.
--
--  ii. Simetría: ∀(x, y) ∈ R, (y, x) ∈ R.
--       esSimetrica r = and [(y, x) ∈ r | (x, y) <- r]                             (sim)
--
--  iii. Antisimetría: ∀(x, y) ∈ R, (y, x) ∈ R ⟹ x = y.
--       esAntisimetrica r = and [x == y | (x, y) <- r, (y, x) ∈ r]                 (antisim)
--     La implicación p ⟹ q sólo se revisa en los pares donde p es verdadera (la guarda (y, x) ∈ r filtra); donde p es falsa la implicación vale y no hace falta revisarla.
--
--  iv. Transitividad: ∀(x, y), (y, z) ∈ R, (x, z) ∈ R.
--       esTransitiva r = and [(x, z) ∈ r | (x, y) <- r, (y', z) <- r, y == y']      (trans)
--     Los dos generadores recorren todas las parejas de pares de R y la guarda y == y' se queda con las que "se encadenan".
--
--  Corrección: cada comprensión genera exactamente los casos que recorre el cuantificador (los x de A, los pares de R o las parejas encadenadas de pares de R), y and es verdadero si y sólo si todos cumplen la condición.
--  Terminación: las listas son finitas, así que cada comprensión se termina de recorrer.
--  Costo (en comparaciones, con n = |R| y m = |A|): reflexiva O(m·n), simétrica O(n²), antisimétrica O(n²), transitiva O(n³) (n² parejas y, para cada una, un elem de costo n). and se detiene en el primer False, así que una relación que no cumple casi siempre se descarta antes.
--
--  Casos extremos:
--    * La relación vacía es simétrica, antisimétrica y transitiva por vacuidad (no hay pares que revisar); es reflexiva sólo si A = ∅.
--    * Simetría y antisimetría no son opuestas: [(1,2), (2,1), (1,3)] no es ninguna de las dos, y Δ_A es las dos a la vez.
--
--  Notita: según lo que entendí del enunciado, R es una relación SOBRE A (R ⊆ A × A). esReflexiva revisa los (x, x) con x ∈ A, tal como dice la definición, y no revisa que los pares estén en A × A (para eso está esRelacionSobre, del ejercicio 01).
--
--  Caracterizaciones (se usan en los ejercicios 03 y 04; la de la transitividad, R ∘ R ⊆ R, está en el ejercicio 04, que es donde se define la composición):
--
--  P1. R es reflexiva sobre A  ⇔  Δ_A ⊆ R.
--    Es la misma afirmación: (x, x) ∈ Δ_A ⇔ x ∈ A, así que "todo par de Δ_A está en R" dice "para todo x ∈ A, (x, x) ∈ R".
--
--  P2. R es simétrica  ⇔  R⁻¹ ⊆ R  ⇔  R = R⁻¹.
--    (simétrica ⇒ R⁻¹ ⊆ R)   si (y, x) ∈ R⁻¹, entonces (x, y) ∈ R y, por simetría, (y, x) ∈ R.
--    (R⁻¹ ⊆ R ⇒ R = R⁻¹)     invirtiendo los dos lados, R = (R⁻¹)⁻¹ ⊆ R⁻¹; con R⁻¹ ⊆ R, son iguales.
--    (R = R⁻¹ ⇒ simétrica)   si (x, y) ∈ R = R⁻¹, entonces (y, x) ∈ R.
--
--  P3. R es antisimétrica  ⇔  R ∩ R⁻¹ ⊆ Δ  (todo par que está en R y en R⁻¹ es de la forma (x, x)).
--    (x, y) ∈ R ∩ R⁻¹ es lo mismo que (x, y) ∈ R y (y, x) ∈ R; la antisimetría dice que entonces x = y, o sea... (x, y) = (x, x).
--    Consecuencia: si R es simétrica y antisimétrica, R = R ∩ R⁻¹ (por P2) ⊆ Δ, así que todos sus pares son de la forma (x, x).
--
--  Traza:
--    esTransitiva [(1,2), (2,3)]
--      parejas encadenadas: ((1,2), (2,3))                (la única con y == y')
--      = and [(1,3) ∈ [(1,2), (2,3)]] = and [False] = False
--    esTransitiva [(1,2), (2,3), (1,3)]
--      parejas encadenadas: ((1,2), (2,3))                (otra vez la única)
--      = and [(1,3) ∈ [(1,2), (2,3), (1,3)]] = and [True] = True

esReflexiva :: Eq a => [a] -> Relacion a -> Bool
esReflexiva a r = and [(x, x) `elem` r | x <- a]

esSimetrica :: Eq a => Relacion a -> Bool
esSimetrica r = and [(y, x) `elem` r | (x, y) <- r]

esAntisimetrica :: Eq a => Relacion a -> Bool
esAntisimetrica r = and [x == y | (x, y) <- r, (y, x) `elem` r]

esTransitiva :: Eq a => Relacion a -> Bool
esTransitiva r = and [(x, z) `elem` r | (x, y) <- r, (y', z) <- r, y == y']

-- El conjunto de los ejemplos y de las pruebas exhaustivas: A = {1, 2, 3}.
conjuntoA :: [Int]
conjuntoA = [1, 2, 3]

-- Relaciones de ejemplo sobre A = {1, 2, 3}, con lo que se espera de cada una: (reflexiva, simétrica, antisimétrica, transitiva).
relacionesEjemplo :: [(String, Relacion Int, (Bool, Bool, Bool, Bool))]
relacionesEjemplo =
  [ ("R1 identidad Δ_A",       [(1, 1), (2, 2), (3, 3)],                         (True,  True,  True,  True ))
  , ("R2 menor o igual ≤",     [(1, 1), (1, 2), (1, 3), (2, 2), (2, 3), (3, 3)], (True,  False, True,  True ))
  , ("R3 bloques {1,2} y {3}", [(1, 1), (1, 2), (2, 1), (2, 2), (3, 3)],         (True,  True,  False, True ))
  , ("R4 menor estricto <",    [(1, 2), (1, 3), (2, 3)],                         (False, False, True,  True ))
  , ("R5 cadena 1 → 2 → 3",    [(1, 2), (2, 3)],                                 (False, False, True,  False))
  , ("R6 ida y vuelta",        [(1, 2), (2, 1)],                                 (False, True,  False, False))
  , ("R7 vacía ∅",             [],                                               (False, True,  True,  True ))
  , ("R8 universal A × A",     [(x, y) | x <- [1, 2, 3], y <- [1, 2, 3]],        (True,  True,  False, True ))
  , ("R9 ninguna",             [(1, 2), (2, 1), (1, 3)],                         (False, False, False, False))
  ]

-- Las cuatro respuestas de una relación sobre A = {1, 2, 3}.
propiedadesDe :: Relacion Int -> (Bool, Bool, Bool, Bool)
propiedadesDe r = (esReflexiva conjuntoA r, esSimetrica r, esAntisimetrica r, esTransitiva r)

-- Un renglón de la tabla de propiedades, con ✓ si coincide con lo esperado.
filaPropiedades :: (String, Relacion Int, (Bool, Bool, Bool, Bool)) -> IO Bool
filaPropiedades (nombre, r, esperado) = do
  let obtenido@(rf, si, an, tr) = propiedadesDe r
  putStrLn ("  " ++ rellena 25 nombre ++ rellena 11 (siNo rf) ++ rellena 11 (siNo si)
            ++ rellena 15 (siNo an) ++ rellena 12 (siNo tr) ++ (if obtenido == esperado then "✓" else "✗"))
  return (obtenido == esperado)

-- Imprime una lista de bloques de texto, de tres en tres, lado a lado.
imprimeDeATres :: [(String, [String])] -> IO ()
imprimeDeATres [] = return ()
imprimeDeATres bloques = do
  mapM_ (putStrLn . ("    " ++)) (ladoALado (take 3 bloques))
  putStrLn ""
  imprimeDeATres (drop 3 bloques)

ejercicio02 :: IO Bool
ejercicio02 = do
  titulo "EJERCICIO 02 — Propiedades de relaciones binarias"
  putStrLn "Matrices de las relaciones de ejemplo sobre A = {1, 2, 3} (renglón x, columna y; X ⇔ (x, y) ∈ R):"
  putStrLn ""
  imprimeDeATres [(nombre, dibujaRelacion conjuntoA r) | (nombre, r, _) <- relacionesEjemplo]
  putStrLn "  En la matriz: reflexiva = diagonal llena; simétrica = la matriz es igual a su transpuesta;"
  putStrLn "  antisimétrica = fuera de la diagonal no hay X en dos casillas simétricas."
  putStrLn ""
  e1 <- ejemplos
          [ ("esReflexiva [1,2,3] [(1,1), (1,2), (2,2), (3,3)]", esReflexiva conjuntoA [(1, 1), (1, 2), (2, 2), (3, 3)], True)
          , ("esReflexiva [1,2,3] [(1,1), (2,2)]",               esReflexiva conjuntoA [(1, 1), (2, 2)],                 False)
          , ("esSimetrica [(1,2), (2,1), (3,3)]",                esSimetrica [(1, 2), (2, 1), (3, 3 :: Int)],            True)
          , ("esAntisimetrica [(1,2), (2,1)]",                   esAntisimetrica [(1, 2), (2, 1 :: Int)],                False)
          , ("esTransitiva [(1,2), (2,3)]",                      esTransitiva [(1, 2), (2, 3 :: Int)],                   False)
          , ("esTransitiva [(1,2), (2,3), (1,3)]",               esTransitiva [(1, 2), (2, 3), (1, 3 :: Int)],           True)
          , ("esTransitiva []    -- por vacuidad",               esTransitiva ([] :: Relacion Int),                      True)
          ]
  putStrLn ""
  putStrLn "Tabla de propiedades (A = {1, 2, 3}; ✓ = coincide con lo esperado):"
  putStrLn ("  " ++ rellena 25 "relación" ++ rellena 11 "reflexiva" ++ rellena 11 "simétrica"
            ++ rellena 15 "antisimétrica" ++ "transitiva")
  oksTabla <- mapM filaPropiedades relacionesEjemplo
  putStrLn ""
  putStrLn "Pruebas automáticas (las 2^9 = 512 relaciones sobre {1,2,3}, contra su matriz booleana):"
  let todas = todasLasRelaciones conjuntoA
      m     = matriz conjuntoA
      linea = conPuntos 18
  ps <- verificaTodas
    [ ( "las cuatro propiedades coinciden con su lectura en la matriz booleana en las " ++ show (length todas) ++ " relaciones"
      , and [ propiedadesDe r == (reflexivaM (m r), simetricaM (m r), antisimetricaM (m r), transitivaM (m r))
            | r <- todas ] )
    , ( "la respuesta no cambia si la lista trae pares repetidos o en otro orden (r ++ r y reverse r)"
      , and [propiedadesDe r' == propiedadesDe r | r <- todas, r' <- [r ++ r, reverse r]] )
    , ( linea "P1 reflexiva" "esReflexiva A R ⇔ Δ_A ⊆ R"
      , and [esReflexiva conjuntoA r == subconjunto (identidad conjuntoA) r | r <- todas] )
    , ( linea "P2 simétrica" "esSimetrica R ⇔ R⁻¹ ⊆ R ⇔ R = R⁻¹"
      , and [ esSimetrica r == subconjunto (inversa r) r && esSimetrica r == mismoConjunto r (inversa r)
            | r <- todas ] )
    , ( linea "P3 antisimétrica" "esAntisimetrica R ⇔ R ∩ R⁻¹ ⊆ Δ"
      , and [esAntisimetrica r == and [x == y | (x, y) <- r, (x, y) `elem` inversa r] | r <- todas] )
    , ( linea "P2 y P3" "simétrica y antisimétrica a la vez ⇔ todos los pares son (x, x)"
      , and [(esSimetrica r && esAntisimetrica r) == and [x == y | (x, y) <- r] | r <- todas] )
    ]
  return (and oksTabla && e1 && ps)

-- ====================================
--  03.- Clasificación de relaciones.
-- ====================================
--
--  Con los predicados del ejercicio 02:
--    esEquivalencia a r = esReflexiva a r && esSimetrica r && esTransitiva r           (equiv)
--    esOrdenParcial a r = esReflexiva a r && esAntisimetrica r && esTransitiva r       (orden)
--  (&&) evalúa en corto circuito: en cuanto una propiedad falla ya no se revisan las demás (por eso la transitividad, la más cara, va al final).
--
--  Corrección: son las definiciones de cada clase, y la corrección de cada propiedad se justificó en el ejercicio 02.
--
--  Notita: con estas definiciones (las del enunciado) un orden parcial es reflexivo, así que el orden estricto < no es un orden parcial (no es reflexivo); su cerradura reflexiva, ≤, sí lo es.
--
--  E1 (equivalencia y orden parcial a la vez).  Si R ⊆ A × A:  esEquivalencia A R ∧ esOrdenParcial A R  ⇔  R = Δ_A.
--    (⇐) Δ_A es reflexiva sobre A, simétrica ((x, x) se invierte en sí mismo), antisimétrica (sólo tiene pares (x, x)) y transitiva ((x, x), (x, x) ⇒ (x, x)).
--    (⇒) Δ_A ⊆ R por P1. Si (x, y) ∈ R, por simetría (y, x) ∈ R y por antisimetría x = y; como R ⊆ A × A, x ∈ A y (x, y) = (x, x) ∈ Δ_A. Entonces R ⊆ Δ_A.
--
--  E2 (clases de equivalencia).  Si R es de equivalencia sobre A, las clases [x] = {y ∈ A : x R y} forman una partición de A:
--    * Ninguna es vacía y entre todas cubren a A: x ∈ [x] por reflexividad.
--    * Dos clases son iguales o ajenas: si z ∈ [x] ∩ [y], entonces x R z y y R z; por simetría z R y, y por transitividad x R y.
--      Así, si y R w, también x R w (transitividad): [y] ⊆ [x]; y como y R x (simetría), [x] ⊆ [y].
--    * x R y ⇔ [x] = [y]   (⇒ es el punto anterior con z = y; ⇐ porque y ∈ [y] = [x]).
--    clases a r calcula el conjunto cociente A/R: toma el primer elemento x que falta, guarda su clase y sigue con los elementos que no quedaron en ella:
--      reparte []       = []
--      reparte (x : xs) = [x] : reparte [y | y <- xs, y ∉ [x]]
--    Termina porque la lista de la llamada recursiva sale de xs, que es más corta. Las clases quedan en el orden en que aparece su primer elemento en A.
--
--  E3 (diagrama de Hasse).  Si R es un orden parcial sobre A, sus cubrimientos son los pares (x, y) ∈ R con x ≠ y tales que no hay ningún z (distinto de x y de y) con x R z y z R y: es lo que se dibuja en el diagrama de Hasse.
--    Con las cerraduras del ejercicio 04 se recupera el orden completo:   R = cerraduraReflexiva A (cerraduraTransitiva (cubrimientos R)).
--    (⊇) Los cubrimientos están en R, y R es transitiva y reflexiva; como cada cerradura es la MENOR relación con su propiedad que contiene a su argumento (C3 y C1 del ejercicio 04), todo queda dentro de R.
--    (⊆) Los pares (x, x) los pone la cerradura reflexiva. Para (x, y) ∈ R con x ≠ y, sea I(x, y) = {z ∉ {x, y} : x R z ∧ z R y}; inducción fuerte sobre |I(x, y)|:
--        si I(x, y) = ∅, (x, y) es un cubrimiento. Si no, se toma z ∈ I(x, y); por transitividad I(x, z) ⊆ I(x, y) e I(z, y) ⊆ I(x, y), y ninguno de los dos contiene a z, así que son más chicos
--        (un w ∈ I(x, z) no puede ser y: si lo fuera, y R z y z R y, y por antisimetría z = y; igual con I(z, y) y x).
--        Por HI, (x, z) y (z, y) están en la cerradura transitiva de los cubrimientos y, por transitividad, también (x, y).

esEquivalencia :: Eq a => [a] -> Relacion a -> Bool
esEquivalencia a r = esReflexiva a r && esSimetrica r && esTransitiva r

esOrdenParcial :: Eq a => [a] -> Relacion a -> Bool
esOrdenParcial a r = esReflexiva a r && esAntisimetrica r && esTransitiva r

-- [x] = {y ∈ A : x R y}.
claseDe :: Eq a => [a] -> Relacion a -> a -> [a]
claseDe a r x = [y | y <- sinDuplicados a, (x, y) `elem` r]

-- El conjunto cociente A/R (cuando R es de equivalencia).
clases :: Eq a => [a] -> Relacion a -> [[a]]
clases a r = reparte (sinDuplicados a)
  where
    reparte []       = []
    reparte (x : xs) = c : reparte [y | y <- xs, y `notElem` c]
      where
        c = claseDe a r x

-- Los cubrimientos de un orden parcial (las aristas del diagrama de Hasse).
cubrimientos :: Eq a => Relacion a -> Relacion a
cubrimientos r =
  sinDuplicados [ (x, y) | (x, y) <- r, x /= y
                , null [z | z <- campo r, z /= x, z /= y, (x, z) `elem` r, (z, y) `elem` r] ]

-- Ejemplitos de la clasificación.
--   x ≡ y (mód 3) sobre {0, …, 5}.
modulo3 :: Relacion Int
modulo3 = [(x, y) | x <- [0 .. 5], y <- [0 .. 5], (x - y) `mod` 3 == 0]

--   x divide a y, sobre los divisores de 12.
divisores12 :: [Int]
divisores12 = [1, 2, 3, 4, 6, 12]

divisibilidad :: Relacion Int
divisibilidad = [(x, y) | x <- divisores12, y <- divisores12, y `mod` x == 0]

--   "tiene la misma longitud que", sobre unas palabras (las funciones son polimórficas: también sirven con String).
palabrasEj :: [String]
palabrasEj = ["sol", "mar", "luna", "casa", "ave"]

mismaLongitud :: Relacion String
mismaLongitud = [(p, q) | p <- palabrasEj, q <- palabrasEj, length p == length q]

-- (nombre, A, R, lo que se espera: (¿equivalencia?, ¿orden parcial?)).
clasificacionEjemplo :: [(String, [Int], Relacion Int, (Bool, Bool))]
clasificacionEjemplo =
  [ ("≡ (mód 3) sobre {0,…,5}",        [0 .. 5],    modulo3,                  (True,  False))
  , ("divisibilidad sobre div(12)",     divisores12, divisibilidad,            (False, True ))
  , ("R1 identidad Δ_A",                conjuntoA,   relacion "R1 identidad Δ_A",       (True,  True ))
  , ("R2 menor o igual ≤",              conjuntoA,   relacion "R2 menor o igual ≤",     (False, True ))
  , ("R3 bloques {1,2} y {3}",          conjuntoA,   relacion "R3 bloques {1,2} y {3}", (True,  False))
  , ("R4 menor estricto <",             conjuntoA,   relacion "R4 menor estricto <",    (False, False))
  , ("R7 vacía ∅",                      conjuntoA,   relacion "R7 vacía ∅",             (False, False))
  , ("R8 universal A × A",              conjuntoA,   relacion "R8 universal A × A",     (True,  False))
  ]
  where
    relacion nombre = case [r | (n, r, _) <- relacionesEjemplo, n == nombre] of
                        (r : _) -> r
                        []      -> []

filaClasificacion :: (String, [Int], Relacion Int, (Bool, Bool)) -> IO Bool
filaClasificacion (nombre, a, r, esperado) = do
  let obtenido@(eq, op) = (esEquivalencia a r, esOrdenParcial a r)
  putStrLn ("  " ++ rellena 30 nombre ++ rellena 14 (siNo eq) ++ rellena 15 (siNo op)
            ++ (if obtenido == esperado then "✓" else "✗"))
  return (obtenido == esperado)

-- Cuántas relaciones sobre {1, …, n} tienen cada propiedad (se revisan las 2^(n²) relaciones).
conteo :: Int -> [Int]
conteo n = length rs : [length [r | r <- rs, p r] | p <- predicados]
  where
    u          = [1 .. n] :: [Int]
    rs         = todasLasRelaciones u
    predicados = [esReflexiva u, esSimetrica, esAntisimetrica, esTransitiva, esEquivalencia u, esOrdenParcial u]

-- Los valores conocidos: 2^(n²), 2^(n²−n), 2^(n(n+1)/2), 2^n·3^(n(n−1)/2), y las sucesiones de relaciones transitivas (OEIS A006905), de equivalencias (números de Bell, A000110) y de órdenes parciales (A001035).
conocidos :: Int -> [Int]
conocidos n =
  [ 2 ^ (n * n), 2 ^ (n * n - n), 2 ^ (n * (n + 1) `div` 2), 2 ^ n * 3 ^ (n * (n - 1) `div` 2)
  , [1, 2, 13, 171, 3994] !! n, [1, 1, 2, 5, 15] !! n, [1, 1, 3, 19, 219] !! n ]

encabezadosConteo :: [String]
encabezadosConteo = ["relaciones", "reflexivas", "simétricas", "antisimétricas", "transitivas", "equivalencias", "órdenes parciales"]

-- Un renglón de la tabla de conteo (números alineados a la derecha bajo su encabezado), con ✓ si coincide con los valores conocidos.
filaConteo :: Int -> IO Bool
filaConteo n = do
  let obtenidos = conteo n
      alinea w s = replicate (w - length s) ' ' ++ s
  putStrLn ("    " ++ show n ++ "  " ++ unwords [alinea (length e) (show v) | (e, v) <- zip encabezadosConteo obtenidos]
            ++ (if obtenidos == conocidos n then "   ✓" else "   ✗  (se esperaba " ++ show (conocidos n) ++ ")"))
  return (obtenidos == conocidos n)

-- ¿Las listas cs forman una partición de A? (no vacías, ajenas dos a dos y entre todas cubren A).
esParticion :: Eq a => [a] -> [[a]] -> Bool
esParticion a cs =
  and [not (null c) | c <- cs]
    && and [null [x | x <- c, x `elem` d] | (i, c) <- zip [0 :: Int ..] cs, (j, d) <- zip [0 ..] cs, i < j]
    && and [or [x `elem` c | c <- cs] | x <- a]
    && and [x `elem` a | c <- cs, x <- c]

-- x R y ⇔ x y y están en la misma clase.
respetaClases :: Eq a => [a] -> Relacion a -> [[a]] -> Bool
respetaClases a r cs = and [((x, y) `elem` r) == or [x `elem` c && y `elem` c | c <- cs] | x <- a, y <- a]

ejercicio03 :: IO Bool
ejercicio03 = do
  titulo "EJERCICIO 03 — Clasificación de relaciones"
  putStrLn "Matrices de dos ejemplos (A con 6 elementos):"
  putStrLn ""
  mapM_ (putStrLn . ("    " ++))
        (ladoALado [ ("x ≡ y (mód 3)", dibujaRelacion [0 .. 5] modulo3)
                   , ("x divide a y", dibujaRelacion divisores12 divisibilidad) ])
  putStrLn ""
  e1 <- ejemplos
          [ ("esEquivalencia [0..5] modulo3",               esEquivalencia [0 .. 5] modulo3,               True)
          , ("esOrdenParcial [0..5] modulo3",               esOrdenParcial [0 .. 5] modulo3,               False)
          , ("esEquivalencia divisores12 divisibilidad",    esEquivalencia divisores12 divisibilidad,      False)
          , ("esOrdenParcial divisores12 divisibilidad",    esOrdenParcial divisores12 divisibilidad,      True)
          , ("esEquivalencia palabrasEj mismaLongitud",     esEquivalencia palabrasEj mismaLongitud,       True)
          ]
  putStrLn ""
  putStrLn "Tabla de clasificación (✓ = coincide con lo esperado):"
  putStrLn ("  " ++ rellena 30 "relación" ++ rellena 14 "equivalencia" ++ "orden parcial")
  oksTabla <- mapM filaClasificacion clasificacionEjemplo
  putStrLn ""
  putStrLn "Clases de equivalencia (E2: forman una partición de A):"
  e2 <- ejemplo "clases [0..5] modulo3" (clases [0 .. 5] modulo3) [[0, 3], [1, 4], [2, 5]]
  e3 <- ejemplo "clases palabrasEj mismaLongitud"
                (clases palabrasEj mismaLongitud) [["sol", "mar", "ave"], ["luna", "casa"]]
  putStrLn ""
  putStrLn "Diagrama de Hasse de la divisibilidad (E3: sus cubrimientos reconstruyen el orden):"
  e4 <- ejemplo "cubrimientos divisibilidad"
                (cubrimientos divisibilidad) [(1, 2), (1, 3), (2, 4), (2, 6), (3, 6), (4, 12), (6, 12)]
  putStrLn "           12"
  putStrLn "          /  \\        (cada arista sube de x a y cuando y cubre a x)"
  putStrLn "         4    6"
  putStrLn "          \\  / \\"
  putStrLn "           2    3"
  putStrLn "            \\  /"
  putStrLn "             1"
  e5 <- ejemplo "mismoConjunto (cerraduraReflexiva divisores12 (cerraduraTransitiva (cubrimientos divisibilidad))) divisibilidad"
                (mismoConjunto (cerraduraReflexiva divisores12 (cerraduraTransitiva (cubrimientos divisibilidad))) divisibilidad)
                True
  putStrLn ""
  putStrLn "Conteo exhaustivo: cuántas de las 2^(n²) relaciones sobre {1, …, n} tienen cada propiedad"
  putStrLn "(✓ = coincide con 2^(n²), 2^(n²−n), 2^(n(n+1)/2), 2^n·3^(n(n−1)/2) y las sucesiones conocidas"
  putStrLn " de relaciones transitivas, números de Bell y órdenes parciales):"
  putStrLn ("    n  " ++ unwords encabezadosConteo)
  oksConteo <- mapM filaConteo [0 .. 4]
  putStrLn ""
  putStrLn "Pruebas automáticas (las 512 relaciones sobre {1,2,3}, contra su matriz booleana):"
  let todas         = todasLasRelaciones conjuntoA
      m             = matriz conjuntoA
      equivalencias = [r | r <- todas, reflexivaM (m r), simetricaM (m r), transitivaM (m r)]
      ordenes       = [r | r <- todas, reflexivaM (m r), antisimetricaM (m r), transitivaM (m r)]
      linea         = conPuntos 18
  ps <- verificaTodas
    [ ( "esEquivalencia y esOrdenParcial coinciden con la matriz en las " ++ show (length todas) ++ " relaciones"
      , and [ esEquivalencia conjuntoA r == (reflexivaM (m r) && simetricaM (m r) && transitivaM (m r))
              && esOrdenParcial conjuntoA r == (reflexivaM (m r) && antisimetricaM (m r) && transitivaM (m r))
            | r <- todas ] )
    , ( linea "E1 las dos clases" "esEquivalencia A R ∧ esOrdenParcial A R ⇔ R = Δ_A"
      , and [ (esEquivalencia conjuntoA r && esOrdenParcial conjuntoA r) == mismoConjunto r (identidad conjuntoA)
            | r <- todas ] )
    , ( linea "E2 clases" ("A/R es una partición y x R y ⇔ [x] = [y] (las " ++ show (length equivalencias)
                           ++ " equivalencias y los ejemplos)")
      , and [esParticion conjuntoA cs && respetaClases conjuntoA r cs | r <- equivalencias, let cs = clases conjuntoA r]
        && esParticion [0 .. 5] (clases [0 .. 5] modulo3) && respetaClases [0 .. 5] modulo3 (clases [0 .. 5] modulo3)
        && esParticion palabrasEj (clases palabrasEj mismaLongitud)
        && respetaClases palabrasEj mismaLongitud (clases palabrasEj mismaLongitud) )
    , ( linea "E3 Hasse" ("cerraduraReflexiva A (cerraduraTransitiva (cubrimientos R)) = R (los " ++ show (length ordenes)
                          ++ " órdenes parciales)")
      , and [ mismoConjunto (cerraduraReflexiva conjuntoA (cerraduraTransitiva (cubrimientos r))) r
              && subconjunto (cubrimientos r) r && and [x /= y | (x, y) <- cubrimientos r]
              && todosDistintos (cubrimientos r)
            | r <- ordenes ] )
    ]
  return (and oksTabla && and oksConteo && and [e1, e2, e3, e4, e5, ps])

-- =================================
--  04.- Composición y cerraduras.
-- =================================
--
--  La cerradura de R con respecto a una propiedad (reflexiva, simétrica o transitiva) es la MENOR relación —con respecto a ⊆— que tiene esa propiedad y contiene a R.
--  Existe porque la intersección de todas las relaciones con la propiedad que contienen a R (hay al menos una: la relación universal) vuelve a tener la propiedad.
--  Las definiciones de abajo la construyen directamente, y cada demostración prueba tres cosas: (a) contiene a R, (b) tiene la propiedad y (c) está contenida en cualquier S que tenga la propiedad y contenga a R.
--  Todas devuelven relaciones sin pares repetidos: la composición termina con sinDuplicados y las cerraduras se arman con union (ejercicio 01).

-- =============================
--  i. composicion: R ∘ S.
-- =============================
--
--  Especificación: R ∘ S = {(x, z) | ∃y, (x, y) ∈ R ∧ (y, z) ∈ S}, sin pares repetidos.
--
--  Definición (traducción literal; el ∃y es la pareja de generadores encadenados por y == y'):
--    composicion r s = sinDuplicados [(x, z) | (x, y) <- r, (y', z) <- s, y == y']       (comp)
--  Varios testigos y pueden producir el mismo par (x, z) (como (1,4) en la traza de abajo); sinDuplicados deja uno solo.
--
--  Notita: en algunos libros se escribe S ∘ R para "primero R y después S" (como en la composición de funciones). Con base en las instrucciones uso el orden del enunciado: composicion r s = R ∘ S, primero R y luego S.
--
--  Costo: |R| · |S| parejas en la comprensión, más O(k²) de sinDuplicados sobre los k pares que salen.
--
--  Propiedades:
--
--  K1 (transitividad con composición).  R es transitiva  ⇔  R ∘ R ⊆ R.
--    (x, z) ∈ R ∘ R significa que hay un y con (x, y), (y, z) ∈ R; la transitividad dice justo que entonces (x, z) ∈ R. Es la misma afirmación.
--
--  K2 (monotonía).  Si R ⊆ R' y S ⊆ S', entonces R ∘ S ⊆ R' ∘ S'   (el mismo testigo y sirve).
--
--  K3 (asociatividad).  (R ∘ S) ∘ T = R ∘ (S ∘ T).
--    (x, w) ∈ (R ∘ S) ∘ T  ⇔  ∃z ((x, z) ∈ R ∘ S ∧ (z, w) ∈ T)  ⇔  ∃z ∃y ((x, y) ∈ R ∧ (y, z) ∈ S ∧ (z, w) ∈ T)
--                          ⇔  ∃y ((x, y) ∈ R ∧ (y, w) ∈ S ∘ T)  ⇔  (x, w) ∈ R ∘ (S ∘ T).
--
--  K4 (la identidad es neutra).  Si R ⊆ A × A:  Δ_A ∘ R = R = R ∘ Δ_A.
--    (x, z) ∈ Δ_A ∘ R  ⇔  ∃y (x = y ∈ A ∧ (y, z) ∈ R)  ⇔  (x, z) ∈ R   (x ∈ A porque R ⊆ A × A). Igual por la derecha.
--
--  K5 (inversa de una composición).  (R ∘ S)⁻¹ = S⁻¹ ∘ R⁻¹   (se invierte el orden).
--    (z, x) ∈ (R ∘ S)⁻¹  ⇔  ∃y ((x, y) ∈ R ∧ (y, z) ∈ S)  ⇔  ∃y ((z, y) ∈ S⁻¹ ∧ (y, x) ∈ R⁻¹)  ⇔  (z, x) ∈ S⁻¹ ∘ R⁻¹.
--
--  La composición no es conmutativa: con R = [(1,2)] y S = [(2,3), (3,1)], R ∘ S = [(1,3)] pero S ∘ R = [(3,2)].
--
--  Traza:
--    composicion [(1,2), (1,3)] [(2,4), (3,4)]
--      parejas encadenadas: ((1,2), (2,4)) y ((1,3), (3,4))
--      = sinDuplicados [(1,4), (1,4)] = [(1,4)]            (dos testigos, y = 2 y y = 3, para el mismo par)

composicion :: Eq a => Relacion a -> Relacion a -> Relacion a
composicion r s = sinDuplicados [(x, z) | (x, y) <- r, (y', z) <- s, y == y']

-- ==========================================
--  ii. cerraduraReflexiva: R ∪ Δ_A.
-- ==========================================
--
--  Especificación: la menor relación reflexiva sobre A que contiene a R.
--  Definición:  cerraduraReflexiva a r = union r (identidad a)       (cr)    agrega, al final, los (x, x) con x ∈ A que faltan.
--
--  C1. (a) R ⊆ R ∪ Δ_A.
--      (b) Δ_A ⊆ R ∪ Δ_A, así que es reflexiva (P1).
--      (c) si S es reflexiva sobre A y R ⊆ S, entonces Δ_A ⊆ S (P1) y R ∪ Δ_A ⊆ S.
--  Costo: O((|R| + |A|)²), por union.

cerraduraReflexiva :: Eq a => [a] -> Relacion a -> Relacion a
cerraduraReflexiva a r = union r (identidad a)

-- ==========================================
--  iii. cerraduraSimetrica: R ∪ R⁻¹.
-- ==========================================
--
--  Especificación: la menor relación simétrica que contiene a R.
--  Definición:  cerraduraSimetrica r = union r (inversa r)            (cs)    agrega (y, x) por cada (x, y) ∈ R (si no estaba).
--
--  C2. (a) R ⊆ R ∪ R⁻¹.
--      (b) (R ∪ R⁻¹)⁻¹ = R⁻¹ ∪ R, así que es simétrica (P2).
--      (c) si S es simétrica y R ⊆ S, entonces R⁻¹ ⊆ S⁻¹ = S (P2) y R ∪ R⁻¹ ⊆ S.
--  Costo: O(|R|²), por inversa y union.

cerraduraSimetrica :: Eq a => Relacion a -> Relacion a
cerraduraSimetrica r = union r (inversa r)

-- ===========================================================
--  iv. cerraduraTransitiva: R⁺, iterando hasta un punto fijo.
-- ===========================================================
--
--  Especificación: R⁺, la menor relación transitiva que contiene a R.
--
--  Definición (iterando composiciones hasta alcanzar un punto fijo):
--    T_1     = R  (sin repetidos)
--    T_{k+1} = T_k ∪ (T_k ∘ T_k)                                     (ct.paso)
--    cerraduraTransitiva r = el primer T_k con T_{k+1} = T_k         (ct.fijo)
--  Como union agrega al final, T_k ⊆ T_{k+1}; y como ninguna de las dos tiene repetidos, T_{k+1} = T_k ⇔ |T_{k+1}| = |T_k|, así que basta comparar longitudes.
--
--  Terminación: sea m = |campo(R)|. La composición no inventa elementos (x sale de un par de T_k y z de otro), así que todo T_k ⊆ campo(R) × campo(R), que tiene m² pares.
--    Mientras no se llega al punto fijo, T_{k+1} tiene al menos un par más que T_k, así que no puede haber más de m² iteraciones.
--    De hecho son muchas menos. Por inducción, T_k contiene a R^j para todo 1 ≤ j ≤ 2^(k−1): cada paso duplica la longitud de los caminos que cubre, porque R^i ∘ R^j = R^(i+j) (K3).
--    Y todo par de R⁺ se une con un camino de a lo más m pasos (uno más largo repite algún elemento y se puede acortar).
--    Así, con m ≥ 1, T_k = R⁺ en cuanto 2^(k−1) ≥ m, y se calculan a lo más ⌈log₂ m⌉ + 1 composiciones (la última sólo confirma el punto fijo).
--
--  C3 (corrección). Sea T* el punto fijo.
--    (a) R = T_1 ⊆ T_2 ⊆ … ⊆ T*.
--    (b) T* = T* ∪ (T* ∘ T*) dice que T* ∘ T* ⊆ T*, así que T* es transitiva (K1).
--    (c) Sea S transitiva con R ⊆ S. Por inducción sobre k, T_k ⊆ S: T_1 = R ⊆ S; y si T_k ⊆ S, entonces T_k ∘ T_k ⊆ S ∘ S ⊆ S (K2 y K1), así que T_{k+1} ⊆ S. En particular T* ⊆ S.
--    Entonces T* = R⁺.
--
--  Traza (el ejemplo del enunciado; m = 4, así que a lo más ⌈log₂ 4⌉ + 1 = 3 composiciones):
--    T_1 = [(1,2), (2,3), (3,4)]
--    T_1 ∘ T_1 = [(1,3), (2,4)]                   T_2 = [(1,2), (2,3), (3,4), (1,3), (2,4)]
--    T_2 ∘ T_2 = [(1,3), (2,4), (1,4)]            T_3 = [(1,2), (2,3), (3,4), (1,3), (2,4), (1,4)]
--    T_3 ∘ T_3 = [(1,3), (2,4), (1,4)] ⊆ T_3      T_4 = T_3: punto fijo.

-- Un paso de la iteración: T ∪ (T ∘ T).
pasoTransitivo :: Eq a => Relacion a -> Relacion a
pasoTransitivo t = union t (composicion t t)

cerraduraTransitiva :: Eq a => Relacion a -> Relacion a
cerraduraTransitiva r = puntoFijo (sinDuplicados r)
  where
    puntoFijo t
      | length t' == length t = t
      | otherwise             = puntoFijo t'
      where
        t' = pasoTransitivo t

-- T_1, T_2, …, T* (la misma iteración, guardando cada paso para mostrar el proceso).
iteracionesTransitiva :: Eq a => Relacion a -> [Relacion a]
iteracionesTransitiva r = itera (sinDuplicados r)
  where
    itera t
      | length t' == length t = [t]
      | otherwise             = t : itera t'
      where
        t' = pasoTransitivo t

-- ==============================================================
--  Extra: cerraduraEquivalencia (la menor equivalencia sobre A).
-- ==============================================================
--
--  cerraduraEquivalencia a r = cerraduraTransitiva (cerraduraSimetrica (cerraduraReflexiva a r))     (ce)
--
--  C4. (a) Contiene a R: cada cerradura contiene a su argumento.
--      (b) Es reflexiva (contiene a Δ_A), simétrica y transitiva. La cerradura transitiva de una relación simétrica sigue siendo simétrica:
--          si T_k es simétrica, (T_k ∘ T_k)⁻¹ = T_k⁻¹ ∘ T_k⁻¹ = T_k ∘ T_k (K5 y P2), así que T_{k+1} = T_k ∪ (T_k ∘ T_k) también lo es (inducción sobre k).
--      (c) Si Q es de equivalencia y R ⊆ Q, aplicando C1, C2 y C3 (en ese orden) cada cerradura queda contenida en Q.
--  Con E2 (ejercicio 03), sus clases son las "componentes" que R conecta.
--
--  Notita: el orden importa. La cerradura simétrica de una relación transitiva puede dejar de ser transitiva: con R = [(1,2), (3,2)],
--  cerraduraSimetrica (cerraduraTransitiva R) = [(1,2), (3,2), (2,1), (2,3)], que tiene (1,2) y (2,3) pero no (1,3). Por eso la transitiva va al final.

cerraduraEquivalencia :: Eq a => [a] -> Relacion a -> Relacion a
cerraduraEquivalencia a r = cerraduraTransitiva (cerraduraSimetrica (cerraduraReflexiva a r))

-- Ejemplito: un árbol genealógico. La composición de "es padre o madre de" consigo misma es "es abuelo o abuela de", y su cerradura transitiva es "es ancestro de".
padreDe :: Relacion String
padreDe = [("Abel", "Beto"), ("Beto", "Carla"), ("Beto", "Dani"), ("Carla", "Eva")]

-- ⌈log₂ m⌉ (para la cota del número de composiciones).
techoLog2 :: Int -> Int
techoLog2 m = length (takeWhile (< m) (iterate (* 2) 1))

-- Muestra T_1, T_2, … hasta el punto fijo, con los pares que agrega cada composición.
muestraIteraciones :: (Eq a, Show a) => Relacion a -> IO ()
muestraIteraciones r =
  case iteracionesTransitiva r of
    [] -> return ()
    ts@(t1 : _) -> do
      let k        = length ts
          ancho    = maximum (0 : [length (show t) | t <- ts])
          renglon i t extra = putStrLn ("    T" ++ show i ++ " = " ++ rellena ancho (show t) ++ "   " ++ extra)
      renglon (1 :: Int) t1 "(T1 = R, sin repetidos)"
      mapM_ (\(i, (t, t')) -> renglon i t' ("T" ++ show (i - 1) ++ " ∘ T" ++ show (i - 1) ++ " agrega "
                                            ++ show [p | p <- t', p `notElem` t]))
            (zip [2 :: Int ..] (zip ts (drop 1 ts)))
      putStrLn ("    T" ++ show (k + 1) ++ " = T" ++ show k ++ "   (T" ++ show k ++ " ∘ T" ++ show k ++ " ⊆ T" ++ show k
                ++ ": punto fijo; se calcularon " ++ show k ++ " composiciones)")

ejercicio04 :: IO Bool
ejercicio04 = do
  titulo "EJERCICIO 04 — Composición y cerraduras"
  putStrLn "i. composicion — R ∘ S = {(x, z) | ∃y, (x, y) ∈ R ∧ (y, z) ∈ S}:"
  e1 <- ejemplos
          [ ("composicion [(1,2), (1,3)] [(2,4), (3,4)]   -- dos testigos, un solo par", composicion [(1, 2), (1, 3)] [(2, 4), (3, 4)], [(1, 4) :: (Int, Int)])
          , ("composicion [(1,2)] [(2,3), (3,1)]",                                     composicion [(1, 2)] [(2, 3), (3, 1)],          [(1, 3)])
          , ("composicion [(2,3), (3,1)] [(1,2)]          -- no es conmutativa",         composicion [(2, 3), (3, 1)] [(1, 2)],          [(3, 2)])
          ]
  e2 <- ejemplo "composicion padreDe padreDe   -- \"es abuelo o abuela de\""
                (composicion padreDe padreDe) [("Abel", "Carla"), ("Abel", "Dani"), ("Beto", "Eva")]
  putStrLn ""
  putStrLn "ii. y iii. cerraduraReflexiva y cerraduraSimetrica:"
  e3 <- ejemplos
          [ ("cerraduraReflexiva [1,2,3] [(1,2), (2,3)]", cerraduraReflexiva conjuntoA [(1, 2), (2, 3)], [(1, 2), (2, 3), (1, 1), (2, 2), (3, 3)])
          , ("cerraduraReflexiva [1,2,3] [(1,1), (1,2)]", cerraduraReflexiva conjuntoA [(1, 1), (1, 2)], [(1, 1), (1, 2), (2, 2), (3, 3)])
          , ("cerraduraSimetrica [(1,2), (2,3)]",         cerraduraSimetrica [(1, 2), (2, 3)],           [(1, 2), (2, 3), (2, 1), (3, 2)])
          , ("cerraduraSimetrica [(1,2), (2,1), (3,3)]",  cerraduraSimetrica [(1, 2), (2, 1), (3, 3)],   [(1, 2), (2, 1), (3, 3)])
          ]
  putStrLn ""
  putStrLn "iv. cerraduraTransitiva — T1 = R,  T(k+1) = Tk ∪ (Tk ∘ Tk)  hasta un punto fijo:"
  e4 <- ejemplo "cerraduraTransitiva [(1,2), (2,3), (3,4)]"
                (cerraduraTransitiva [(1, 2), (2, 3), (3, 4)]) [(1, 2), (2, 3), (3, 4), (1, 3), (2, 4), (1, 4) :: (Int, Int)]
  muestraIteraciones [(1, 2), (2, 3), (3, 4) :: (Int, Int)]
  e5 <- ejemplos
          [ ("cerraduraTransitiva [(1,2), (2,1)]   -- un ciclo: aparecen (1,1) y (2,2)", cerraduraTransitiva [(1, 2), (2, 1)], [(1, 2), (2, 1), (1, 1), (2, 2) :: (Int, Int)])
          , ("cerraduraTransitiva []",                                                  cerraduraTransitiva [],               [])
          ]
  e6 <- ejemplo "cerraduraTransitiva padreDe   -- \"es ancestro de\""
                (cerraduraTransitiva padreDe)
                [ ("Abel", "Beto"), ("Beto", "Carla"), ("Beto", "Dani"), ("Carla", "Eva")
                , ("Abel", "Carla"), ("Abel", "Dani"), ("Beto", "Eva"), ("Abel", "Eva") ]
  putStrLn ""
  putStrLn "Extra: cerraduraEquivalencia (C4) y por qué la transitiva va al final:"
  e7 <- ejemplos
          [ ("clases [1..5] (cerraduraEquivalencia [1..5] [(1,2), (2,3), (4,5)])"
            , clases [1 .. 5] (cerraduraEquivalencia [1 .. 5] [(1, 2), (2, 3), (4, 5)]), [[1, 2, 3], [4, 5 :: Int]]) ]
  e8 <- ejemplos
          [ ("esTransitiva (cerraduraSimetrica (cerraduraTransitiva [(1,2), (3,2)]))"
            , esTransitiva (cerraduraSimetrica (cerraduraTransitiva [(1, 2), (3, 2 :: Int)])), False)
          , ("esTransitiva (cerraduraTransitiva (cerraduraSimetrica [(1,2), (3,2)]))"
            , esTransitiva (cerraduraTransitiva (cerraduraSimetrica [(1, 2), (3, 2 :: Int)])), True)
          ]
  putStrLn ""
  putStrLn "Las cuatro cerraduras de R = [(1,2), (2,3)] sobre A = {1, 2, 3}:"
  putStrLn ""
  let r0 = [(1, 2), (2, 3)] :: Relacion Int
  mapM_ (putStrLn . ("    " ++))
        (ladoALado [ ("R", dibujaRelacion conjuntoA r0)
                   , ("reflexiva", dibujaRelacion conjuntoA (cerraduraReflexiva conjuntoA r0))
                   , ("simétrica", dibujaRelacion conjuntoA (cerraduraSimetrica r0))
                   , ("transitiva", dibujaRelacion conjuntoA (cerraduraTransitiva r0))
                   , ("equivalencia", dibujaRelacion conjuntoA (cerraduraEquivalencia conjuntoA r0)) ])
  putStrLn ""
  putStrLn "Pruebas automáticas (las 512 relaciones sobre {1,2,3}; oráculo: matriz booleana y Warshall):"
  let todas         = todasLasRelaciones conjuntoA
      m             = matriz conjuntoA
      muestra       = [r | (i, r) <- zip [0 :: Int ..] todas, i `mod` 8 == 0]
      chica         = [r | (i, r) <- zip [0 :: Int ..] todas, i `mod` 32 == 0]
      reflexivas    = [s | s <- todas, reflexivaM (m s)]
      simetricas    = [s | s <- todas, simetricaM (m s)]
      transitivas   = [s | s <- todas, transitivaM (m s)]
      equivalencias = [s | s <- todas, reflexivaM (m s), simetricaM (m s), transitivaM (m s)]
      conRepetidos r = r ++ reverse r
      iguales r s   = m r == m s
      linea         = conPuntos 18
  ps <- verificaTodas
    [ ( "composicion R S = producto booleano de sus matrices (" ++ show (length muestra * length muestra)
        ++ " pares de una muestra y los 512 pares (R, R))"
      , and [m (composicion r s) == productoBool (m r) (m s) | r <- muestra, s <- muestra]
        && and [m (composicion r r) == productoBool (m r) (m r) | r <- todas] )
    , ( "composicion no repite pares, aunque las relaciones de entrada traigan repetidos"
      , and [todosDistintos (composicion (conRepetidos r) (conRepetidos s)) | r <- muestra, s <- muestra] )
    , ( linea "K1 transitividad" "esTransitiva R ⇔ R ∘ R ⊆ R"
      , and [esTransitiva r == subconjunto (composicion r r) r | r <- todas] )
    , ( linea "K3 asociatividad" ("(R ∘ S) ∘ T = R ∘ (S ∘ T) en " ++ show (length chica ^ (3 :: Int)) ++ " ternas")
      , and [iguales (composicion (composicion r s) t) (composicion r (composicion s t)) | r <- chica, s <- chica, t <- chica] )
    , ( linea "K4 identidad" "Δ_A ∘ R = R = R ∘ Δ_A"
      , and [ iguales (composicion (identidad conjuntoA) r) r && iguales (composicion r (identidad conjuntoA)) r
            | r <- todas ] )
    , ( linea "K5 inversa" "(R ∘ S)⁻¹ = S⁻¹ ∘ R⁻¹"
      , and [iguales (inversa (composicion r s)) (composicion (inversa s) (inversa r)) | r <- muestra, s <- muestra] )
    , ( linea "C1 reflexiva" ("= R ∪ Δ_A, reflexiva, contiene a R y es la menor (contra las " ++ show (length reflexivas) ++ " reflexivas)")
      , and [ m c == [[p || i == j | (j, p) <- zip [0 :: Int ..] renglon] | (i, renglon) <- zip [0 ..] (m r)]
              && reflexivaM (m c) && subconjunto r c && and [subconjunto c s | s <- reflexivas, subconjunto r s]
            | r <- todas, let c = cerraduraReflexiva conjuntoA r ] )
    , ( linea "C2 simétrica" ("= R ∪ R⁻¹, simétrica, contiene a R y es la menor (contra las " ++ show (length simetricas) ++ " simétricas)")
      , and [ m c == zipWith (zipWith (||)) (m r) (transpose (m r))
              && simetricaM (m c) && subconjunto r c && and [subconjunto c s | s <- simetricas, subconjunto r s]
            | r <- todas, let c = cerraduraSimetrica r ] )
    , ( linea "C3 transitiva" ("= Warshall, transitiva, contiene a R y es la menor (contra las " ++ show (length transitivas) ++ " transitivas)")
      , and [ m c == warshall (m r)
              && transitivaM (m c) && subconjunto r c && and [subconjunto c s | s <- transitivas, subconjunto r s]
            | r <- todas, let c = cerraduraTransitiva r ] )
    , ( linea "C3 iteraciones" "se calculan a lo más ⌈log₂ m⌉ + 1 composiciones (m = |campo(R)| ≥ 1)"
      , and [length (iteracionesTransitiva r) <= techoLog2 (length (campo r)) + 1 | r <- todas, not (null r)]
        && last (iteracionesTransitiva [(1, 2), (2, 3), (3, 4 :: Int)]) == cerraduraTransitiva [(1, 2), (2, 3), (3, 4)] )
    , ( linea "C4 equivalencia" ("es de equivalencia, contiene a R y es la menor (contra las " ++ show (length equivalencias) ++ " equivalencias)")
      , and [ esEquivalencia conjuntoA c && subconjunto r c && and [subconjunto c q | q <- equivalencias, subconjunto r q]
            | r <- todas, let c = cerraduraEquivalencia conjuntoA r ] )
    , ( "las cerraduras son idempotentes (aplicarlas dos veces = una vez)"
      , and [ cerraduraReflexiva conjuntoA (cerraduraReflexiva conjuntoA r) == cerraduraReflexiva conjuntoA r
              && cerraduraSimetrica (cerraduraSimetrica r) == cerraduraSimetrica r
              && cerraduraTransitiva (cerraduraTransitiva r) == cerraduraTransitiva r
            | r <- todas ] )
    , ( "si R ya tiene la propiedad, su cerradura es R misma (mismos pares, mismo orden)"
      , and [ (not (esReflexiva conjuntoA r) || cerraduraReflexiva conjuntoA r == r)
              && (not (esSimetrica r) || cerraduraSimetrica r == r)
              && (not (esTransitiva r) || cerraduraTransitiva r == r)
            | r <- todas ] )
    , ( "ninguna cerradura repite pares, aunque R traiga repetidos (R ++ reverse R)"
      , and [ todosDistintos (cerraduraReflexiva conjuntoA r') && todosDistintos (cerraduraSimetrica r')
              && todosDistintos (cerraduraTransitiva r') && todosDistintos (cerraduraEquivalencia conjuntoA r')
            | r <- todas, let r' = conRepetidos r ] )
    , ( "el orden importa: hay relaciones con cerraduraSimetrica (cerraduraTransitiva R) no transitiva"
      , or [not (esTransitiva (cerraduraSimetrica (cerraduraTransitiva r))) | r <- todas] )
    ]
  return (and [e1, e2, e3, e4, e5, e6, e7, e8, ps])

-- ========================
--  Programa listo k listo.
-- ========================

main :: IO ()
main = do
  hSetEncoding stdout utf8
  r01 <- ejercicio01
  r02 <- ejercicio02
  r03 <- ejercicio03
  r04 <- ejercicio04
  titulo "RESUMEN"
  putStrLn ("  Ejercicio 01: " ++ estado r01)
  putStrLn ("  Ejercicio 02: " ++ estado r02)
  putStrLn ("  Ejercicio 03: " ++ estado r03)
  putStrLn ("  Ejercicio 04: " ++ estado r04)
  putStrLn ""
  putStrLn (if and [r01, r02, r03, r04]
              then "  TODAS LAS PRUEBAS PASARON ✓"
              else "  HAY PRUEBAS QUE FALLARON ✗")
