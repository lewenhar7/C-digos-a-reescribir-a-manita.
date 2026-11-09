{-
	Nombre del módulo: Practica3
	Información de la versión: 4.0 (Practica3)
	Autor: Oscar Leonardo Olvera Ruiz.
	Profesor: Ulises Rodríguez Domínguez.
	Ayudante: Amir Gilberto Hidalgo Carrillo.
	Ayudante de laboratorio: Rodrigo Alejandro Sánchez Morales.
	Fecha: Miércoles 28 de octubre del 2026.
	Copyright: © 2026 Oscar Leonardo Olvera Ruiz. Uso académico, Facultad de Ciencias, UNAM.
-}

{-
  ==================
  ¿Cómo ejecutarlo? 
  ==================
    runghc Practica3.hs            es la demostración de los diez ejercicios, con sus pruebas automáticas.
 
  O bien, se compila:
  
    ghc Practica3.hs -o practica3
    ./practica3
 
  El programa imprime los resultados de los diez ejercicios (con los ejemplos del enunciado) y al final un resumen de las pruebas.
  Se resuelven los 10 ejercicios (el enunciado pide al menos 7; el 06 vale un punto extra).
  Todas las funciones se definen por recursión pura: casos base y casos recursivos con coincidencia de patrones, sin funciones de orden superior (como filter, map o fold).
  Lo que hace falta de la biblioteca (longitud, reverso, concatenación, tomar, quitar, potencia...) se define con funciones auxiliares recursivas propias.
  Las pruebas automáticas sí usan la biblioteca estándar (comprensiones de lista, length, zip, words...) como oráculo independiente de las soluciones; no forman parte de ellas.
  Se usa únicamente la biblioteca estándar (base).
-}

-- Defino el módulo principal para que el programa se pueda compilar como un ejecutable.
module Main where

-- Lo uso sólo en las pruebas: "digitToInt" convierte un carácter ('0'...'9') en su valor numérico y me sirve para tener una definición de referencia del ejercicio 09 que sea independiente de la mía.
import Data.Char (digitToInt)

-- Será para las pruebas del ejercicio 03: "sort" me sirve para comprobar que la codificación conserva las mismas letras, sin importar el orden.
import Data.List (sort)

-- Se usa para forzar la salida de la consola a UTF-8 y evitar que los caracteres especiales (✓, ✗, —, ≤, →) se rompan al imprimir.
import System.IO (hSetEncoding, stdout, utf8)

-- ==========
--  Contexto.
-- ==========
--
--  En esta práctica no se pueden usar funciones predefinidas de orden superior, así que las funciones que me hacen falta las defino yo por recursión sobre la lista: "longitud", "anexa", "invierte", "toma" y "quita" hacen lo mismo que length, (++), reverse, take y drop.

-- Longitud de una lista.
longitud :: [a] -> Int
longitud []       = 0
longitud (_ : xs) = 1 + longitud xs

-- Concatenación de dos listas (o sea... equivale a (++)).
anexa :: [a] -> [a] -> [a]
anexa []       ys = ys
anexa (x : xs) ys = x : anexa xs ys

-- Reverso de una lista (recursión con acumulador).
invierte :: [a] -> [a]
invierte xs = invierteAc xs []

invierteAc :: [a] -> [a] -> [a]
invierteAc []       acc = acc
invierteAc (x : xs) acc = invierteAc xs (x : acc)

-- Los primeros n elementos de una lista (todos, si hay menos de n).
toma :: Int -> [a] -> [a]
toma n _ | n <= 0 = []
toma _ []         = []
toma n (x : xs)   = x : toma (n - 1) xs

-- La lista sin sus primeros n elementos.
quita :: Int -> [a] -> [a]
quita n xs | n <= 0 = xs
quita _ []          = []
quita n (_ : xs)    = quita (n - 1) xs

-- --------------------------------------------------------
--  Presentación en pantalla y utilidades para las pruebas.
-- --------------------------------------------------------

titulo :: String -> IO ()
titulo s = do
  putStrLn ""
  putStrLn (replicate 76 '=')
  putStrLn s
  putStrLn (replicate 76 '=')

-- Imprime una lista de líneas, una por renglón. La hice con recursión sobre la lista para no usar mapM_ (que es de orden superior).
imprimeLineas :: [String] -> IO ()
imprimeLineas []       = return ()
imprimeLineas (l : ls) = do
  putStrLn l
  imprimeLineas ls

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

-- Todas las listas de longitud exactamente n con elementos del alfabeto (para generar las entradas de las pruebas).
listasDeLongitud :: [a] -> Int -> [[a]]
listasDeLongitud _ 0 = [[]]
listasDeLongitud alfabeto n =
  [x : xs | x <- alfabeto, xs <- listasDeLongitud alfabeto (n - 1)]

-- Todas las listas de longitud 0, 1, ..., k.
listasHasta :: [a] -> Int -> [[a]]
listasHasta alfabeto k = [xs | n <- [0 .. k], xs <- listasDeLongitud alfabeto n]

estado :: Bool -> String
estado True  = "✓ todas las pruebas pasaron"
estado False = "✗ hay pruebas que fallaron"

-- ============================================
--  01.- Limpieza de logs del sistema (listas).
-- ============================================
--
--  Especificación: limpiarRegistros e xs es la lista que resulta de quitar de xs todas las apariciones de e, conservando el orden de los demás elementos:  limpiarRegistros e xs = [x | x <- xs, x /= e].
--
--  Definición recursiva (sobre la estructura de la lista):
--    caso base       limpiarRegistros e []       = []
--    caso recursivo  limpiarRegistros e (x : xs) = limpiarRegistros e xs       si x = e
--                    limpiarRegistros e (x : xs) = x : limpiarRegistros e xs   si x ≠ e
--
--  Terminación: cada llamada recursiva recibe la cola, que es una lista más corta; como las listas son finitas se llega a [] y el caso base termina.
--
--  Corrección (inducción sobre la longitud de xs):
--    Base: xs = []. Los dos lados valen [].
--    Paso: xs = x : r y la propiedad vale para r. Si x = e, el lado derecho descarta x y queda [y | y <- r, y /= e], que por hipótesis es limpiarRegistros e r, justo lo que devuelve la función. Si x ≠ e, el lado derecho es x : [y | y <- r, y /= e] = x : limpiarRegistros e r.
--
--  Traza:
--    limpiarRegistros 404 [200,404,500]
--      = 200 : limpiarRegistros 404 [404,500]      (200 ≠ 404)
--      = 200 : limpiarRegistros 404 [500]          (404 = 404: se descarta)
--      = 200 : 500 : limpiarRegistros 404 []       (500 ≠ 404)
--      = 200 : 500 : []  =  [200,500]

limpiarRegistros :: Int -> [Int] -> [Int]
limpiarRegistros _ [] = []
limpiarRegistros codigo (x : xs)
  | x == codigo = limpiarRegistros codigo xs
  | otherwise   = x : limpiarRegistros codigo xs

ejercicio01 :: IO Bool
ejercicio01 = do
  titulo "EJERCICIO 01 — Limpieza de logs del sistema (listas)"
  ej <- ejemplo "limpiarRegistros 404 [200, 404, 500, 404, 200]"
                (limpiarRegistros 404 [200, 404, 500, 404, 200]) [200, 500, 200]
  putStrLn ""
  putStrLn "Pruebas automáticas (contra la definición por comprensión [x | x <- xs, x /= e]):"
  let listas = listasHasta [1, 2, 3] 5
  ps <- verificaTodas
    [ ( "las " ++ show (length listas) ++ " listas sobre {1,2,3} de longitud ≤ 5, con cada código e ∈ {0,…,4}"
      , and [limpiarRegistros e xs == [x | x <- xs, x /= e] | xs <- listas, e <- [0 .. 4]] )
    , ( "el código ya no aparece en el resultado"
      , and [not (elem e (limpiarRegistros e xs)) | xs <- listas, e <- [0 .. 4]] )
    , ( "limpiar dos veces es lo mismo que limpiar una (idempotencia)"
      , and [limpiarRegistros e (limpiarRegistros e xs) == limpiarRegistros e xs | xs <- listas, e <- [0 .. 4]] )
    ]
  return (ej && ps)

-- =================================================
--  02.- Separación de actas de evaluación (listas).
-- =================================================
--
--  Especificación: separarActas cs = (acreditados, noAcreditados), con  acreditados = [c | c <- cs, c >= 6.0]  y  noAcreditados = [c | c <- cs, c < 6.0],  y ambas listas en el orden original.
--
--  Para recorrer la lista UNA sola vez, la llamada recursiva devuelve la tupla del resto y la cabeza se coloca en la lista que le corresponde:
--    caso base       separarActas []       = ([], [])
--    caso recursivo  separarActas (c : cs) = (c : a, n)    si c >= 6.0
--                                          = (a, c : n)    si c <  6.0
--                    donde (a, n) = separarActas cs
--
--  Terminación: la cola es más corta en cada llamada. Costo: una llamada por elemento, es decir O(n).
--
--  Corrección (inducción sobre la longitud): en la base ([], []) es el par de listas vacías. En el paso, por hipótesis (a, n) separa correctamente a cs; la cabeza c cae en exactamente una de las dos listas, según su calificación, y se coloca al frente, de modo que el orden relativo se conserva.
--
--  Traza:
--    separarActas [8.5, 5.9]
--      = (8.5 : a, n)  donde (a, n) = separarActas [5.9]        (8.5 >= 6.0)
--    separarActas [5.9]
--      = (a', 5.9 : n')  donde (a', n') = separarActas []        (5.9 <  6.0)
--      = ([], [5.9])
--    de modo que  separarActas [8.5, 5.9] = ([8.5], [5.9]).

separarActas :: [Float] -> ([Float], [Float])
separarActas [] = ([], [])
separarActas (c : cs)
  | c >= 6.0  = (c : acreditados, noAcreditados)
  | otherwise = (acreditados, c : noAcreditados)
  where
    (acreditados, noAcreditados) = separarActas cs

ejercicio02 :: IO Bool
ejercicio02 = do
  titulo "EJERCICIO 02 — Separación de actas de evaluación (listas)"
  ej <- ejemplo "separarActas [8.5, 5.9, 10.0, 4.0, 6.0]"
                (separarActas [8.5, 5.9, 10.0, 4.0, 6.0]) ([8.5, 10.0, 6.0], [5.9, 4.0])
  putStrLn ""
  putStrLn "Pruebas automáticas (contra la definición por comprensión):"
  let calificaciones = [0.0, 5.9, 6.0, 6.1, 10.0] :: [Float]
      listas         = listasHasta calificaciones 5
  ps <- verificaTodas
    [ ( "las " ++ show (length listas) ++ " listas de calificaciones de longitud ≤ 5 (incluye el límite 6.0)"
      , and [ separarActas cs == ([c | c <- cs, c >= 6.0], [c | c <- cs, c < 6.0]) | cs <- listas ] )
    , ( "ninguna calificación se pierde ni se repite: |acreditados| + |no acreditados| = |lista|"
      , and [ length a + length n == length cs | cs <- listas, let (a, n) = separarActas cs ] )
    ]
  return (ej && ps)

-- ==================================================
--  03.- Codificación de mensajes (listas y cadenas).
-- ==================================================
--
--  Los pasos del enunciado y las funciones que los implementan:
--     i.    palabras   :: String -> [String]          separa la cadena por espacios.
--     ii.   longitudes :: [String] -> [Int]           longitud de cada palabra.
--     iii.  une        :: [String] -> String          concatena todas las palabras.
--     iv.   reagrupa   :: Int -> String -> [String]   grupos de n letras (el último puede ser más corto).
--     v.    inversas   :: [String] -> [String]        invierte cada grupo.
--     vi.   une                                       (otra vez).
--     vii.  agrupa     :: [Int] -> String -> [String] grupos con las longitudes dadas.
--     viii. frase      :: [String] -> String          une con un espacio entre palabras.
--
--     clave s = frase (agrupa (invierte (longitudes ps)) (une (inversas (reagrupa 4 (une ps)))))  donde ps = palabras s.
--
--  Ecuaciones recursivas (cada una con su caso base y su caso recursivo):
--     palabras []       = []                      palabras (' ' : cs) = palabras cs
--     palabras cs       = p : palabras resto      donde (p, resto) = separaPalabra cs
--     longitudes []     = []                      longitudes (p : ps) = longitud p : longitudes ps
--     une []            = []                      une (p : ps)        = anexa p (une ps)
--     reagrupa n []     = []                      reagrupa n cs       = toma n cs : reagrupa n (quita n cs)
--     inversas []       = []                      inversas (g : gs)   = invierte g : inversas gs
--     agrupa [] cs      = []                      agrupa (n : ns) cs  = toma n cs : agrupa ns (quita n cs)
--     frase []          = []     frase [p] = p    frase (p : ps)      = anexa p (' ' : frase ps)
--
--  Por qué funciona (invariantes):
--   * reagrupa, inversas y une conservan el número de letras; por eso la suma de las longitudes invertidas [7,3,2,4] es la longitud de la cadena y agrupa la reparte exactamente, sin que sobre ni falte nada.
--   * Las palabras del resultado tienen las mismas letras que las originales y sus longitudes son las del original en orden inverso.
--
--  Terminación: en todas las ecuaciones el argumento de la llamada recursiva es estructuralmente menor (una cola) o, en reagrupa, una cadena más corta (se quitan n ≥ 1 letras).

-- Separa el prefijo sin espacios del resto (que empieza en el primer espacio, si lo hay).
separaPalabra :: String -> (String, String)
separaPalabra [] = ([], [])
separaPalabra (c : cs)
  | c == ' '  = ([], c : cs)
  | otherwise = (c : p, resto)
  where
    (p, resto) = separaPalabra cs

-- i. Las palabras de una cadena. Se separan por espacios y los espacios repetidos no producen palabras vacías.
palabras :: String -> [String]
palabras [] = []
palabras (c : cs)
  | c == ' '  = palabras cs
  | otherwise = p : palabras resto
  where
    (p, resto) = separaPalabra (c : cs)

-- ii. La longitud de cada palabra.
longitudes :: [String] -> [Int]
longitudes []       = []
longitudes (p : ps) = longitud p : longitudes ps

-- iii. Concatena todas las palabras.
une :: [String] -> String
une []       = []
une (p : ps) = anexa p (une ps)

-- iv. Agrupa las letras de n en n (el último grupo puede quedar más corto). Notita: si n ≤ 0 no se puede avanzar, entonces dejo toda la cadena en un solo grupo (así no se cicla).
reagrupa :: Int -> String -> [String]
reagrupa _ [] = []
reagrupa n cs
  | n <= 0    = [cs]
  | otherwise = toma n cs : reagrupa n (quita n cs)

-- v. Invierte cada grupo de caracteres.
inversas :: [String] -> [String]
inversas []       = []
inversas (g : gs) = invierte g : inversas gs

-- vii. Reagrupa la cadena con las longitudes dadas.
agrupa :: [Int] -> String -> [String]
agrupa [] _        = []
agrupa (n : ns) cs = toma n cs : agrupa ns (quita n cs)

-- viii. Une las palabras poniendo un espacio entre ellas.
frase :: [String] -> String
frase []       = []
frase [p]      = p
frase (p : ps) = anexa p (' ' : frase ps)

-- La función principal, o sea... la que encadena todo el proceso.
clave :: String -> String
clave s = frase (agrupa (invierte (longitudes ps)) (une (inversas (reagrupa 4 (une ps)))))
  where
    ps = palabras s

sinEspacios :: String -> String
sinEspacios cs = [c | c <- cs, c /= ' ']

ejercicio03 :: IO Bool
ejercicio03 = do
  titulo "EJERCICIO 03 — Codificación de mensajes (listas y cadenas)"
  let mensaje = "eres lo que piensas"
      pals    = palabras mensaje
      lens    = longitudes pals
      junto1  = une pals
      bloques = reagrupa 4 junto1
      invert  = inversas bloques
      junto2  = une invert
      finales = agrupa (invierte lens) junto2
  putStrLn ("  Mensaje: " ++ show mensaje)
  a1 <- ejemplo "i.    palabras"                      pals    ["eres", "lo", "que", "piensas"]
  a2 <- ejemplo "ii.   longitudes"                    lens    [4, 2, 3, 7]
  a3 <- ejemplo "iii.  une"                           junto1  "eresloquepiensas"
  a4 <- ejemplo "iv.   reagrupa 4"                    bloques ["eres", "loqu", "epie", "nsas"]
  a5 <- ejemplo "v.    inversas"                      invert  ["sere", "uqol", "eipe", "sasn"]
  a6 <- ejemplo "vi.   une"                           junto2  "sereuqoleipesasn"
  a7 <- ejemplo "vii.  agrupa (invierte lens)"        finales ["sereuqo", "lei", "pe", "sasn"]
  a8 <- ejemplo "viii. frase"                         (frase finales) "sereuqo lei pe sasn"
  putStrLn ""
  a9 <- ejemplo "clave \"eres lo que piensas\""       (clave "eres lo que piensas") "sereuqo lei pe sasn"
  putStrLn ""
  putStrLn "Pruebas automáticas (cadenas sobre {a, b, espacio}):"
  let cadenas = listasHasta "ab " 7
  ps <- verificaTodas
    [ ( "palabras coincide con words en las " ++ show (length cadenas) ++ " cadenas de longitud ≤ 7"
      , and [palabras s == words s | s <- cadenas] )
    , ( "frase (palabras s) = unwords (words s): une con un solo espacio"
      , and [frase (palabras s) == unwords (words s) | s <- cadenas] )
    , ( "reagrupar en grupos de 4 y volver a unir devuelve la cadena"
      , and [une (reagrupa 4 s) == s | s <- cadenas] )
    , ( "agrupar con las longitudes de las palabras deshace une"
      , and [agrupa (longitudes (palabras s)) (une (palabras s)) == palabras s | s <- cadenas] )
    , ( "clave conserva las letras (sin contar los espacios)"
      , and [sort (sinEspacios (clave s)) == sort (sinEspacios s) | s <- cadenas] )
    , ( "las palabras del resultado tienen las longitudes del original en orden inverso"
      , and [longitudes (palabras (clave s)) == reverse (longitudes (palabras s)) | s <- cadenas] )
    , ( "clave \"\" = \"\" (cadena vacía)"
      , clave "" == "" )
    ]
  return (and [a1, a2, a3, a4, a5, a6, a7, a8, a9, ps])

-- ==============================
--  04.- Búsqueda en crucigramas.
-- ==============================
--
--  Especificación: buscaCrucigrama l pos lon ps es la lista de las palabras de ps (en su orden) que tienen exactamente lon letras y la letra l en la posición pos (se cuenta desde 0). Si pos no está en [0, lon) ninguna palabra puede cumplirlo y el resultado es [].
--
--  (i) Por comprensión:
--        buscaCrucigramaComp l pos lon ps = [p | p <- ps, length p == lon, 0 <= pos, pos < lon, p !! pos == l]
--      Las condiciones se evalúan de izquierda a derecha y se detienen en la primera que falla, así que (!!) sólo se usa con una posición válida.
--
--  (ii) Por recursión (sobre la lista de palabras):
--    caso base       buscaCrucigrama l pos lon []       = []
--    caso recursivo  buscaCrucigrama l pos lon (p : ps) = p : resto    si p encaja
--                                                       = resto        si no
--                    donde resto = buscaCrucigrama l pos lon ps
--    y "p encaja" ≡ longitud p = lon y tieneLetraEn l pos p, con la auxiliar recursiva:
--      tieneLetraEn l n (c : cs) = c = l  si n = 0;  tieneLetraEn l (n - 1) cs  si n > 0;  False  si n < 0 o la palabra se acabó.
--
--  Notita: con base en las instrucciones entiendo que las dos versiones son la misma función hecha de dos maneras. El enunciado les da el mismo nombre (buscaCrucigrama) pero en un mismo archivo no pueden existir dos funciones con el mismo nombre, así que la de comprensión se llama buscaCrucigramaComp y la recursiva conserva buscaCrucigrama.
--
--  Terminación: cada llamada recursiva recibe una lista (o una palabra) más corta.

-- (i) Por comprensión.
buscaCrucigramaComp :: Char -> Int -> Int -> [String] -> [String]
buscaCrucigramaComp l pos lon ps =
  [p | p <- ps, length p == lon, 0 <= pos, pos < lon, p !! pos == l]

-- ¿La palabra tiene la letra l en la posición n (desde 0)?
tieneLetraEn :: Char -> Int -> String -> Bool
tieneLetraEn _ _ [] = False
tieneLetraEn l n (c : cs)
  | n < 0     = False
  | n == 0    = c == l
  | otherwise = tieneLetraEn l (n - 1) cs

-- ¿La palabra tiene exactamente lon letras y la letra l en la posición pos?
encaja :: Char -> Int -> Int -> String -> Bool
encaja l pos lon p = longitud p == lon && tieneLetraEn l pos p

-- (ii) Por recursión.
buscaCrucigrama :: Char -> Int -> Int -> [String] -> [String]
buscaCrucigrama _ _ _ [] = []
buscaCrucigrama l pos lon (p : ps)
  | encaja l pos lon p = p : resto
  | otherwise          = resto
  where
    resto = buscaCrucigrama l pos lon ps

ejercicio04 :: IO Bool
ejercicio04 = do
  titulo "EJERCICIO 04 — Búsqueda en crucigramas"
  let dadas = ["ocaso", "acabado", "ocupado"]
  e1 <- ejemplo "buscaCrucigramaComp 'c' 1 7 [\"ocaso\", \"acabado\", \"ocupado\"]   -- (i) por comprensión"
                (buscaCrucigramaComp 'c' 1 7 dadas) ["acabado", "ocupado"]
  e2 <- ejemplo "buscaCrucigrama     'c' 1 7 [\"ocaso\", \"acabado\", \"ocupado\"]   -- (ii) por recursión"
                (buscaCrucigrama 'c' 1 7 dadas) ["acabado", "ocupado"]
  putStrLn ""
  putStrLn "Pruebas automáticas (diccionario: las 15 cadenas sobre {a, b} de longitud ≤ 3):"
  let diccionario = listasHasta "ab" 3
  ps <- verificaTodas
    [ ( "la versión recursiva coincide con la de comprensión para l ∈ {a,b}, pos ∈ {-1,…,4}, lon ∈ {0,…,4}"
      , and [ buscaCrucigrama l pos lon diccionario == buscaCrucigramaComp l pos lon diccionario
            | l <- "ab", pos <- [-1 .. 4], lon <- [0 .. 4] ] )
    , ( "toda palabra devuelta tiene longitud lon y la letra l en la posición pos"
      , and [ length p == lon && p !! pos == l
            | l <- "ab", pos <- [0 .. 3], lon <- [0 .. 4], p <- buscaCrucigrama l pos lon diccionario ] )
    , ( "el resultado conserva el orden del diccionario"
      , and [ buscaCrucigrama l pos lon diccionario == [p | p <- diccionario, elem p (buscaCrucigrama l pos lon diccionario)]
            | l <- "ab", pos <- [0 .. 3], lon <- [0 .. 4] ] )
    , ( "una posición fuera de [0, lon) no devuelve nada (ni falla)"
      , buscaCrucigrama 'a' 9 3 diccionario == [] && buscaCrucigrama 'a' (-2) 3 diccionario == [] )
    ]
  return (and [e1, e2, ps])

-- ===========================
--  05.- Distancia de Hamming.
-- ===========================
--
--  Especificación: distanciaHamming xs ys es el número de posiciones en las que los elementos correspondientes de xs y ys son distintos. Sólo cuentan las posiciones que existen en las dos listas (como muestran los ejemplos "romano" / "ron" = 1 y "roma" / "comino" = 2).
--
--  (i) Por recursión (sobre las dos listas a la vez):
--    casos base      distanciaHamming [] ys = 0        distanciaHamming xs [] = 0
--    caso recursivo  distanciaHamming (x : xs) (y : ys) = 1 + distanciaHamming xs ys   si x ≠ y
--                                                       =     distanciaHamming xs ys   si x = y
--
--  (ii) Por comprensión, la segunda manera que pide el enunciado:  distanciaHammingComp xs ys = length [() | (x, y) <- zip xs ys, x /= y]  (zip ya descarta lo que sobra de la lista más larga).
--
--  Terminación: las dos listas se acortan en cada llamada.
--
--  Corrección (inducción sobre min(|xs|, |ys|)): si alguna lista es vacía no hay posiciones que comparar, y en el paso la primera posición aporta 1 exactamente cuando los elementos difieren; el resto de las posiciones es la hipótesis.
--
--  Notita: según lo que entendí, lo que sobra de la lista más larga no cuenta porque ahí no hay un elemento correspondiente con quién comparar (por eso "roma" y "comino" dan 2 y no 4).
--
--  Traza:
--    distanciaHamming "romano" "cama"
--      = 1 + distanciaHamming "omano" "ama"          (r ≠ c)
--      = 1 + (1 + distanciaHamming "mano" "ma")      (o ≠ a)
--      = 1 + (1 + distanciaHamming "ano" "a")        (m = m: no suma)
--      = 1 + (1 + distanciaHamming "no" "")          (a = a: no suma)
--      = 1 + (1 + 0)  =  2                           (la segunda lista se acabó: caso base)

-- (i) Por recursión.
distanciaHamming :: Eq a => [a] -> [a] -> Int
distanciaHamming [] _ = 0
distanciaHamming _ [] = 0
distanciaHamming (x : xs) (y : ys)
  | x /= y    = 1 + distanciaHamming xs ys
  | otherwise = distanciaHamming xs ys

-- (ii) Por comprensión.
distanciaHammingComp :: Eq a => [a] -> [a] -> Int
distanciaHammingComp xs ys = length [() | (x, y) <- zip xs ys, x /= y]

ejercicio05 :: IO Bool
ejercicio05 = do
  titulo "EJERCICIO 05 — Distancia de Hamming"
  putStrLn "(i) Por recursión: distanciaHamming"
  e1 <- ejemplos
          [ ("distanciaHamming \"romano\" \"comino\"", distanciaHamming "romano" "comino", 2)
          , ("distanciaHamming \"romano\" \"camino\"", distanciaHamming "romano" "camino", 3)
          , ("distanciaHamming \"roma\"   \"comino\"", distanciaHamming "roma" "comino", 2)
          , ("distanciaHamming \"roma\"   \"camino\"", distanciaHamming "roma" "camino", 3)
          , ("distanciaHamming \"romano\" \"ron\"",    distanciaHamming "romano" "ron", 1)
          , ("distanciaHamming \"romano\" \"cama\"",   distanciaHamming "romano" "cama", 2)
          , ("distanciaHamming \"romano\" \"rama\"",   distanciaHamming "romano" "rama", 1)
          ]
  putStrLn ""
  putStrLn "(ii) Por comprensión: distanciaHammingComp"
  e2 <- ejemplos
          [ ("distanciaHammingComp \"romano\" \"comino\"", distanciaHammingComp "romano" "comino", 2)
          , ("distanciaHammingComp \"romano\" \"camino\"", distanciaHammingComp "romano" "camino", 3)
          , ("distanciaHammingComp \"roma\"   \"comino\"", distanciaHammingComp "roma" "comino", 2)
          , ("distanciaHammingComp \"roma\"   \"camino\"", distanciaHammingComp "roma" "camino", 3)
          , ("distanciaHammingComp \"romano\" \"ron\"",    distanciaHammingComp "romano" "ron", 1)
          , ("distanciaHammingComp \"romano\" \"cama\"",   distanciaHammingComp "romano" "cama", 2)
          , ("distanciaHammingComp \"romano\" \"rama\"",   distanciaHammingComp "romano" "rama", 1)
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas (cadenas sobre {a, b} de longitud ≤ 4):"
  let cadenas = listasHasta "ab" 4
  ps <- verificaTodas
    [ ( "la versión recursiva coincide con la de comprensión en los " ++ show (length cadenas * length cadenas) ++ " pares"
      , and [distanciaHamming xs ys == distanciaHammingComp xs ys | xs <- cadenas, ys <- cadenas] )
    , ( "simetría: d(x, y) = d(y, x)"
      , and [distanciaHamming xs ys == distanciaHamming ys xs | xs <- cadenas, ys <- cadenas] )
    , ( "d(x, x) = 0"
      , and [distanciaHamming xs xs == 0 | xs <- cadenas] )
    , ( "d(x, y) ≤ min(|x|, |y|)"
      , and [distanciaHamming xs ys <= min (length xs) (length ys) | xs <- cadenas, ys <- cadenas] )
    , ( "con una lista de enteros también funciona (es polimórfica en Eq a)"
      , distanciaHamming [1, 2, 3, 4 :: Int] [1, 0, 3, 0] == 2 )
    ]
  return (and [e1, e2, ps])

-- ================================================================
--  06.- Rastreo en el organigrama (árboles binarios), punto extra.
-- ================================================================
--
--  Un organigrama es un árbol binario: o bien está vacío, o bien es un nodo con un valor y dos subárboles (izquierdo y derecho).
--
--  Especificación: buscarEnOrganigrama x t es True si y sólo si x es el valor de algún nodo de t.
--
--  Definición recursiva (sobre la estructura del árbol):
--    caso base       buscarEnOrganigrama x Vacio          = False
--    caso recursivo  buscarEnOrganigrama x (Nodo v i d)   = x == v || buscarEnOrganigrama x i || buscarEnOrganigrama x d
--  Un organigrama no es un árbol de búsqueda (no hay orden entre los valores), por eso hay que revisar los dos subárboles. (||) evalúa en corto circuito: en cuanto encuentra el elemento ya no recorre el resto.
--
--  Terminación: los subárboles son estructuralmente menores que el árbol.
--
--  Corrección (inducción estructural): Vacio no tiene nodos; en Nodo v i d el elemento está en el árbol si es la raíz o está en alguno de los subárboles, que es lo que dicen las hipótesis de inducción para i y d.

data ArbolBinario a = Vacio
                    | Nodo a (ArbolBinario a) (ArbolBinario a)
  deriving (Show, Eq)

buscarEnOrganigrama :: Eq a => a -> ArbolBinario a -> Bool
buscarEnOrganigrama _ Vacio = False
buscarEnOrganigrama x (Nodo v izq der) =
  x == v || buscarEnOrganigrama x izq || buscarEnOrganigrama x der

-- Ejemplito de organigrama.
organigrama :: ArbolBinario String
organigrama =
  Nodo "Rectoria"
    (Nodo "Facultad de Ciencias"
      (Nodo "Departamento de Matematicas" Vacio Vacio)
      (Nodo "Departamento de Computacion" Vacio Vacio))
    (Nodo "Facultad de Ingenieria"
      Vacio
      (Nodo "Departamento de Mecanica" Vacio Vacio))

-- Dibuja un árbol "de lado". La raíz arriba y cada nivel con más sangría.
lineasArbol :: Show a => String -> Int -> ArbolBinario a -> [String]
lineasArbol _ _ Vacio = []
lineasArbol etiqueta nivel (Nodo v izq der) =
  (replicate (2 * nivel) ' ' ++ etiqueta ++ show v)
    : (lineasArbol "izq: " (nivel + 1) izq ++ lineasArbol "der: " (nivel + 1) der)

-- Los valores del árbol en preorden (para las pruebas).
elementos :: ArbolBinario a -> [a]
elementos Vacio = []
elementos (Nodo v izq der) = v : (elementos izq ++ elementos der)

-- Todas las formas de árbol binario con n nodos, etiquetados en preorden con k, k+1, ... (para las pruebas: hay 1, 1, 2, 5, 14, 42, 132, ... formas).
arboles :: Int -> Int -> [ArbolBinario Int]
arboles 0 _ = [Vacio]
arboles n k =
  [ Nodo k izq der
  | m <- [0 .. n - 1]
  , izq <- arboles m (k + 1)
  , der <- arboles (n - 1 - m) (k + 1 + m) ]

ejercicio06 :: IO Bool
ejercicio06 = do
  titulo "EJERCICIO 06 — Rastreo en el organigrama (árboles binarios)   [punto extra]"
  putStrLn "Organigrama de ejemplo:"
  imprimeLineas (lineasArbol "" 0 organigrama)
  putStrLn ""
  ej <- ejemplos
          [ ("buscarEnOrganigrama \"Departamento de Computacion\" organigrama"
            , buscarEnOrganigrama "Departamento de Computacion" organigrama, True)
          , ("buscarEnOrganigrama \"Departamento de Mecanica\" organigrama"
            , buscarEnOrganigrama "Departamento de Mecanica" organigrama, True)
          , ("buscarEnOrganigrama \"Rectoria\" organigrama"
            , buscarEnOrganigrama "Rectoria" organigrama, True)
          , ("buscarEnOrganigrama \"Facultad de Medicina\" organigrama"
            , buscarEnOrganigrama "Facultad de Medicina" organigrama, False)
          , ("buscarEnOrganigrama 3 Vacio"
            , buscarEnOrganigrama (3 :: Int) Vacio, False)
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas (todas las formas de árbol de hasta 6 nodos, etiquetados 1..n):"
  let todos    = [t | n <- [0 .. 6], t <- arboles n 1]
      pequenos = [t | n <- [0 .. 3], t <- arboles n 1]
  ps <- verificaTodas
    [ ( "buscarEnOrganigrama x t = elem x (elementos t) en los " ++ show (length todos)
        ++ " árboles, con x ∈ {0,…,8}"
      , and [buscarEnOrganigrama x t == elem x (elementos t) | t <- todos, x <- [0 .. 8]] )
    , ( "el valor de la raíz siempre se encuentra, sean cuales sean los subárboles"
      , and [buscarEnOrganigrama v (Nodo v izq der) | v <- [0 .. 3], izq <- pequenos, der <- pequenos] )
    , ( "en el árbol vacío no se encuentra nada"
      , and [not (buscarEnOrganigrama x (Vacio :: ArbolBinario Int)) | x <- [0 .. 8]] )
    ]
  return (and [ej, ps])

-- =================================================
--  07.- Expansión de la factorización de un número.
-- =================================================
--
--  Especificación: expansionFactorizacion [(b1,e1), ..., (bk,ek)] = b1^e1 · ... · bk^ek (el producto vacío vale 1).
--
--  Definición recursiva (sobre la lista de pares):
--    caso base       expansionFactorizacion []             = 1
--    caso recursivo  expansionFactorizacion ((b, e) : xs)  = potencia b e * expansionFactorizacion xs
--  con la auxiliar recursiva (sobre el exponente):
--    potencia b 0 = 1          potencia b e = b * potencia b (e - 1)    si e > 0
--
--  Terminación: la lista se acorta; el exponente baja una unidad por llamada hasta 0 (para e < 0 la potencia no es un entero, y se avisa con un error).
--
--  Corrección: potencia b e = b^e se prueba por inducción sobre e (b^0 = 1 y b^e = b · b^(e-1)); la expansión es un producto de k potencias por inducción sobre k.
--
--  Traza:
--    expansionFactorizacion [(2,2),(3,1),(5,1)]
--      = potencia 2 2 * (potencia 3 1 * (potencia 5 1 * 1))
--      = 4 * (3 * (5 * 1)) = 60

potencia :: Integer -> Integer -> Integer
potencia _ 0 = 1
potencia b e
  | e > 0     = b * potencia b (e - 1)
  | otherwise = error "potencia: exponente negativo"

expansionFactorizacion :: [(Integer, Integer)] -> Integer
expansionFactorizacion []            = 1
expansionFactorizacion ((b, e) : xs) = potencia b e * expansionFactorizacion xs

ejercicio07 :: IO Bool
ejercicio07 = do
  titulo "EJERCICIO 07 — Expansión de la factorización de un número"
  ej <- ejemplos
          [ ("expansionFactorizacion [(2,2), (3,1), (5,1)]", expansionFactorizacion [(2, 2), (3, 1), (5, 1)], 60)
          , ("expansionFactorizacion []",                    expansionFactorizacion [], 1)
          , ("expansionFactorizacion [(7,0), (2,10)]",       expansionFactorizacion [(7, 0), (2, 10)], 1024)
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas (listas de pares con base ∈ {2,3,5} y exponente ∈ {0,…,3}):"
  let pares  = [(b, e) | b <- [2, 3, 5], e <- [0 .. 3]]
      listas = listasHasta pares 3
  ps <- verificaTodas
    [ ( "coincide con product [b ^ e | (b, e) <- xs] en las " ++ show (length listas) ++ " listas de longitud ≤ 3"
      , and [expansionFactorizacion xs == product [b ^ e | (b, e) <- xs] | xs <- listas] )
    , ( "potencia b e = b ^ e para b ∈ {0,…,6} y e ∈ {0,…,12}"
      , and [potencia b e == b ^ e | b <- [0 .. 6], e <- [0 .. 12]] )
    ]
  return (and [ej, ps])

-- ==================================================
--  08.- Sustitución de impares por el siguiente par.
-- ==================================================
--
--  Especificación: sustituyeImpar xs es la lista que resulta de reemplazar cada número impar n de xs por n + 1 (el siguiente par) y dejar igual los pares:  sustituyeImpar xs = [if odd x then x + 1 else x | x <- xs].
--
--  Definición recursiva (sobre la lista):
--    caso base       sustituyeImpar []       = []
--    caso recursivo  sustituyeImpar (x : xs) = (x + 1) : sustituyeImpar xs   si x es impar
--                                            = x : sustituyeImpar xs         si x es par
--  Un número es impar cuando n `mod` 2 = 1 (mod da siempre 0 o 1, también con negativos).
--
--  Terminación: la cola es más corta.
--
--  Corrección: inducción sobre la longitud, igual que en el ejercicio 01; además, n impar ⇒ n + 1 es par, de modo que todos los elementos del resultado son pares.

esImpar :: Int -> Bool
esImpar n = n `mod` 2 == 1

sustituyeImpar :: [Int] -> [Int]
sustituyeImpar [] = []
sustituyeImpar (x : xs)
  | esImpar x = (x + 1) : sustituyeImpar xs
  | otherwise = x : sustituyeImpar xs

ejercicio08 :: IO Bool
ejercicio08 = do
  titulo "EJERCICIO 08 — Sustitución de impares por el siguiente par"
  ej <- ejemplos
          [ ("sustituyeImpar [2,5,7,4]",  sustituyeImpar [2, 5, 7, 4], [2, 6, 8, 4])
          , ("sustituyeImpar [-3,0,-2,1]", sustituyeImpar [-3, 0, -2, 1], [-2, 0, -2, 2])
          , ("sustituyeImpar []",          sustituyeImpar [], [])
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas (listas con elementos de {-3,…,4} y longitud ≤ 4):"
  let listas = listasHasta [-3 .. 4] 4
  ps <- verificaTodas
    [ ( "coincide con la definición por comprensión en las " ++ show (length listas) ++ " listas"
      , and [sustituyeImpar xs == [if odd x then x + 1 else x | x <- xs] | xs <- listas] )
    , ( "todos los elementos del resultado son pares"
      , and [even y | xs <- listas, y <- sustituyeImpar xs] )
    , ( "la longitud se conserva"
      , and [length (sustituyeImpar xs) == length xs | xs <- listas] )
    ]
  return (and [ej, ps])

-- =============================
--  09.- Primitivo de un número.
-- =============================
--
--  Especificación: primitivo n multiplica los dígitos de n y repite el proceso con el resultado hasta que queda un solo dígito.
--
--  Definición recursiva:
--    caso base       primitivo n = n                                  si n < 10
--    caso recursivo  primitivo n = primitivo (producto (digitos n))   si n ≥ 10
--  con las auxiliares (también recursivas):
--    digitos n      los dígitos de n, de izquierda a derecha (con acumulador): digitos n = [n] si n < 10; se separa n `mod` 10 y se sigue con n `div` 10.
--    producto ds    el producto de una lista:  producto [] = 1,  producto (d : ds) = d * producto ds.
--
--  Terminación: la recursión de primitivo no es sobre la estructura de una lista, así que hay que mostrar que n decrece. Si n ≥ 10 tiene k + 1 dígitos (k ≥ 1) y el primero es d ≥ 1, entonces n ≥ d · 10^k, mientras que el producto de sus dígitos es ≤ d · 9^k < d · 10^k ≤ n. El argumento de la llamada recursiva es estrictamente menor y no negativo, así que se llega a un número < 10.
--
--  Traza:
--    primitivo 327 = primitivo (3 * 2 * 7) = primitivo 42 = primitivo (4 * 2) = primitivo 8 = 8

-- Los dígitos de n ≥ 0, de izquierda a derecha.
digitos :: Integer -> [Integer]
digitos n = digitosAc n []

digitosAc :: Integer -> [Integer] -> [Integer]
digitosAc m acc
  | m < 10    = m : acc
  | otherwise = digitosAc (m `div` 10) ((m `mod` 10) : acc)

-- El producto de una lista de números.
producto :: [Integer] -> Integer
producto []       = 1
producto (d : ds) = d * producto ds

primitivo :: Integer -> Integer
primitivo n
  | n < 0     = error "primitivo: se requiere un número natural"
  | n < 10    = n
  | otherwise = primitivo (producto (digitos n))

-- La sucesión de números por los que pasa el cálculo (para mostrar el proceso).
cadenaPrimitivo :: Integer -> [Integer]
cadenaPrimitivo n
  | n < 10    = [n]
  | otherwise = n : cadenaPrimitivo (producto (digitos n))

-- Definición independiente para las pruebas (usa show y la biblioteca).
primitivoRef :: Integer -> Integer
primitivoRef n
  | n < 10    = n
  | otherwise = primitivoRef (product [toInteger (digitToInt c) | c <- show n])

ejercicio09 :: IO Bool
ejercicio09 = do
  titulo "EJERCICIO 09 — Primitivo de un número"
  ej <- ejemplos
          [ ("primitivo 327",                 primitivo 327, 8)
          , ("primitivo 7",                   primitivo 7, 7)
          , ("primitivo 277777788888899",     primitivo 277777788888899, 0)
          ]
  putStrLn ""
  ej2 <- ejemplo "cadenaPrimitivo 327   (327 → 3·2·7 = 42 → 4·2 = 8)"
                 (cadenaPrimitivo 327) [327, 42, 8]
  putStrLn ""
  putStrLn "Pruebas automáticas (n = 0, 1, …, 3000):"
  ps <- verificaTodas
    [ ( "coincide con la definición de referencia (dígitos obtenidos con show) en los 3001 casos"
      , and [primitivo n == primitivoRef n | n <- [0 .. 3000]] )
    , ( "el resultado siempre es un solo dígito (0 a 9)"
      , and [primitivo n >= 0 && primitivo n < 10 | n <- [0 .. 3000]] )
    , ( "la sucesión del cálculo es estrictamente decreciente (la terminación)"
      , and [decrece (cadenaPrimitivo n) | n <- [10 .. 3000]] )
    , ( "digitos reconstruye al número: digitos 1203 = [1,2,0,3] y digitos 0 = [0]"
      , digitos 1203 == [1, 2, 0, 3] && digitos 0 == [0] )
    ]
  return (and [ej, ej2, ps])

-- ¿La lista es estrictamente decreciente? (recursión sobre la lista).
decrece :: [Integer] -> Bool
decrece (a : b : resto) = a > b && decrece (b : resto)
decrece _               = True

-- ==================================================
--  10.- Número de bloques de escaleras triangulares.
-- ==================================================
--
--  Una escalera de n escalones tiene 2 bloques en el primero, 4 en el segundo, ..., 2n en el n-ésimo.
--
--  Definición recursiva (sobre n):
--    caso base       numeroBloques 1 = 2
--    caso recursivo  numeroBloques n = 2 * n + numeroBloques (n - 1)     si n > 1
--  (quitar el escalón de arriba deja una escalera de n - 1 escalones).
--
--  Terminación: n decrece una unidad por llamada y se llega a 1.
--
--  Forma cerrada: numeroBloques n = n (n + 1). Inducción: para n = 1 vale 2 = 1 · 2; si vale para n - 1, entonces 2n + (n - 1) n = n (n + 1).
--
--  Notita: según lo que entendí del enunciado, el caso base es la escalera de 1 escalón (2 bloques), por eso para n < 1 la función avisa con un error en lugar de inventar un valor.
--
--  Traza:
--    numeroBloques 3 = 6 + numeroBloques 2 = 6 + (4 + numeroBloques 1) = 6 + (4 + 2) = 12

numeroBloques :: Integer -> Integer
numeroBloques 1 = 2
numeroBloques n
  | n > 1     = 2 * n + numeroBloques (n - 1)
  | otherwise = error "numeroBloques: se requiere n >= 1"

-- La escalera dibujada, donde el escalón k tiene 2k bloques (para mostrar el ejemplo del enunciado).
escalera :: Integer -> [String]
escalera n = [replicate (2 * fromInteger k) 'X' | k <- [1 .. n]]

ejercicio10 :: IO Bool
ejercicio10 = do
  titulo "EJERCICIO 10 — Número de bloques de escaleras triangulares"
  putStrLn "Escalera de 3 escalones:"
  imprimeLineas (escalera 3)
  putStrLn ""
  ej <- ejemplos
          [ ("numeroBloques 1",  numeroBloques 1, 2)
          , ("numeroBloques 3",  numeroBloques 3, 12)
          , ("numeroBloques 10", numeroBloques 10, 110)
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas:"
  ps <- verificaTodas
    [ ( "numeroBloques n = n (n + 1) para n = 1, …, 300"
      , and [numeroBloques n == n * (n + 1) | n <- [1 .. 300]] )
    , ( "numeroBloques n es el número de X de la escalera dibujada, para n = 1, …, 60"
      , and [fromInteger (numeroBloques n) == length (concat (escalera n)) | n <- [1 .. 60]] )
    ]
  return (and [ej, ps])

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
  r05 <- ejercicio05
  r06 <- ejercicio06
  r07 <- ejercicio07
  r08 <- ejercicio08
  r09 <- ejercicio09
  r10 <- ejercicio10
  titulo "RESUMEN"
  putStrLn ("  Ejercicio 01: " ++ estado r01)
  putStrLn ("  Ejercicio 02: " ++ estado r02)
  putStrLn ("  Ejercicio 03: " ++ estado r03)
  putStrLn ("  Ejercicio 04: " ++ estado r04)
  putStrLn ("  Ejercicio 05: " ++ estado r05)
  putStrLn ("  Ejercicio 06: " ++ estado r06 ++ "   (punto extra)")
  putStrLn ("  Ejercicio 07: " ++ estado r07)
  putStrLn ("  Ejercicio 08: " ++ estado r08)
  putStrLn ("  Ejercicio 09: " ++ estado r09)
  putStrLn ("  Ejercicio 10: " ++ estado r10)
  putStrLn ""
  putStrLn (if and [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10]
              then "  TODAS LAS PRUEBAS PASARON ✓"
              else "  HAY PRUEBAS QUE FALLARON ✗")
