{-
	Nombre del módulo: PracticaInduccion
	Información de la versión: 5.0 (PracticaInduccion)
	Autor: Oscar Leonardo Olvera Ruiz.
	Profesor: Ulises Rodríguez Domínguez.
	Ayudante: Amir Gilberto Hidalgo Carrillo.
	Ayudante de laboratorio: Rodrigo Alejandro Sánchez Morales.
	Fecha: Lunes 30 de noviembre del 2026.
	Copyright: © 2026 Oscar Leonardo Olvera Ruiz. Uso académico, Facultad de Ciencias, UNAM.
-}

{-
  ==================
  ¿Cómo ejecutarlo?
  ==================
    runghc PracticaInduccion.hs       es la demostración de los dos ejercicios y de las propiedades, con sus pruebas automáticas.

  O bien, se compila. Como el módulo se llama PracticaInduccion (así lo pide el enunciado) y no Main, hay que indicarle a GHC dónde está main:

    ghc -main-is PracticaInduccion PracticaInduccion.hs -o practica4
    ./practica4

  También se puede cargar en el intérprete para probar las funciones a mano:

    ghci PracticaInduccion.hs
    ghci> aInt (suma (aNat 2) (aNat 3))
    5

  El programa imprime los ejemplos del enunciado, la evaluación paso a paso de cada operación, la verificación empírica de las propiedades demostradas por inducción y al final un resumen de las pruebas.
  Todas las operaciones sobre Nat se definen por coincidencia de patrones y recursión estructural: una ecuación para Cero, otra para Suc n, y la llamada recursiva sólo sobre el subtérmino n. (doble, como lo pide el enunciado, es suma n n y hereda la recursión de suma; aun así incluyo su versión directa y demuestro que es la misma función.)
  Las demostraciones (por inducción matemática y por inducción estructural) están en los comentarios de cada ejercicio.
  Las pruebas automáticas sí usan la biblioteca estándar (comprensiones de lista, iterate, la aritmética de Int...) como oráculo independiente de las soluciones; no forman parte de ellas.
  Se usa únicamente la biblioteca estándar (base).
-}

-- Defino el módulo con el nombre que pide el enunciado. No le pongo lista de exportación, así que al cargarlo en ghci quedan disponibles todas las funciones (y trae su propio main para ejecutarlo con runghc).
module PracticaInduccion where

-- Se usa para forzar la salida de la consola a UTF-8 y evitar que los caracteres especiales (✓, ✗, ≤, ·, ², —) se rompan al imprimir.
import System.IO (hSetEncoding, stdout, utf8)

-- ==========
--  Contexto.
-- ==========
--
--  Los naturales de Peano se construyen con dos reglas:
--    * Cero es un natural (caso base).
--    * Si n es un natural, Suc n (el sucesor de n) también lo es (paso inductivo).
--  y nada más es un natural. Así, el 3 se escribe Suc (Suc (Suc Cero)): el número k es Cero con k constructores Suc encima (lo abrevio Suc^k Cero).
--
--  Principio de inducción matemática (sobre los enteros n ≥ 0):
--    si P(0) y, para todo n ≥ 0, P(n) ⇒ P(n + 1), entonces P(n) vale para todo n ≥ 0.
--
--  Principio de inducción estructural (sobre Nat):
--    si P(Cero) y, para todo natural n, P(n) ⇒ P(Suc n), entonces P(n) vale para todo natural n.
--  Vale porque todo natural se obtiene de Cero aplicando Suc un número finito de veces: siguiendo esas aplicaciones, de P(Cero) se llega a P(n).
--  Es el mismo principio que el anterior, leído sobre los constructores (el ejercicio 01 muestra que Nat y los enteros n ≥ 0 se corresponden uno a uno).
--
--  Recursión estructural: una función sobre Nat se define con una ecuación para Cero y otra para Suc n, y la llamada recursiva sólo se hace sobre n (el subtérmino). Esto da dos cosas:
--    * Terminación: cada llamada quita un Suc y, como el natural es finito, se llega a Cero.
--    * Las demostraciones siguen la forma de la definición: el caso base de la inducción usa la ecuación de Cero, y el paso inductivo la de Suc n junto con la hipótesis de inducción sobre n.
--
--  Notación en las demostraciones:
--    |n|          = aInt n, el número de Suc de n.
--    (suma.2)     la segunda ecuación de suma (igual para las demás funciones); a la derecha de cada paso se indica la ecuación o la propiedad que lo justifica.
--    HI           hipótesis de inducción.
--    En las propiedades con varias variables, la inducción es sobre la primera y las demás quedan fijas (arbitrarias).
--
--  Notita: como Haskell es perezoso, también se puede escribir  infinito = Suc infinito  (o dejar un valor indefinido). Esos valores no se construyen con un número finito de Suc, así que el principio de inducción no habla de ellos (de hecho, aInt infinito no termina). Las demostraciones de esta práctica son para los naturales finitos, que son los que modela la práctica (los que produce aNat).
--
--  Las pruebas automáticas revisan un número finito de casos: no sustituyen a la demostración (eso lo hace la inducción), pero sí detectarían un error en el código o en alguna cuenta de las demostraciones.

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

-- "S4 conmutatividad ........ suma n m = suma m n" (el nombre de la propiedad unido a su enunciado con puntos).
conPuntos :: Int -> String -> String -> String
conPuntos w nombre enunciado = nombre ++ " " ++ replicate (w - length nombre) '.' ++ " " ++ enunciado

estado :: Bool -> String
estado True  = "✓ todas las pruebas pasaron"
estado False = "✗ hay pruebas que fallaron"

-- Los naturales Cero, Suc Cero, …, Suc^k Cero, construidos directamente con los constructores (sin pasar por aNat), para que las pruebas no dependan de lo que se quiere probar.
naturalesHasta :: Int -> [Nat]
naturalesHasta k = take (k + 1) (iterate Suc Cero)

-- =======================================================
--  01.- Definición del tipo inductivo Nat y conversiones.
-- =======================================================
--
--  El tipo:  data Nat = Cero | Suc Nat  (Cero es el caso base y Suc el paso inductivo).
--  Se derivan Show (para imprimirlos como Suc (Suc Cero)) y Eq (dos naturales son iguales si están construidos igual, o sea... si tienen el mismo número de Suc).
--
--  Especificación:
--    aNat n = Suc^n Cero  si n ≥ 0,   y   aNat n = Cero  si n ≤ 0  (los enteros menores o iguales a 0 se tratan como Cero).
--    aInt m = el número de constructores Suc de m.
--
--  Definiciones recursivas:
--    aNat (por inducción matemática sobre el entero n):
--      caso base       aNat n = Cero                 si n ≤ 0          (aNat.1)
--      caso recursivo  aNat n = Suc (aNat (n - 1))   si n > 0          (aNat.2)
--    aInt (por recursión estructural sobre m):
--      caso base       aInt Cero    = 0                                (aInt.1)
--      caso recursivo  aInt (Suc m) = 1 + aInt m                       (aInt.2)
--
--  Notita: aNat no puede hacer coincidencia de patrones con Cero y Suc porque su argumento es un Int, que no es un tipo inductivo; por eso la recursión es sobre el valor de n y el caso base se distingue con una guarda (n ≤ 0), que de paso cubre a los negativos.
--
--  Terminación:
--    aNat: si n > 0, la llamada recursiva recibe n − 1, que es menor y sigue siendo ≥ 0; en n llamadas se llega a 0 (si n ≤ 0 termina de inmediato).
--    aInt: la llamada recursiva recibe m, el subtérmino de Suc m; cada llamada quita un Suc y se llega a Cero.
--
--  Propiedades:
--
--  C1. Para todo natural m:  aInt m ≥ 0.   Inducción estructural sobre m.
--    Base:  aInt Cero = 0 ≥ 0                                              (aInt.1)
--    Paso:  HI: aInt m ≥ 0.   aInt (Suc m) = 1 + aInt m ≥ 1 > 0            (aInt.2, HI)
--
--  C2. Para todo natural m:  aNat (aInt m) = m   (aNat deshace a aInt).   Inducción estructural sobre m.
--    Base:  aNat (aInt Cero) = aNat 0 = Cero                               (aInt.1, aNat.1)
--    Paso:  HI: aNat (aInt m) = m.
--           aNat (aInt (Suc m)) = aNat (1 + aInt m)                         (aInt.2)
--                               = Suc (aNat ((1 + aInt m) − 1))             (aNat.2, porque 1 + aInt m > 0 por C1)
--                               = Suc (aNat (aInt m))
--                               = Suc m                                     (HI)
--
--  C3. Para todo entero n ≥ 0:  aInt (aNat n) = n   (aInt deshace a aNat).   Inducción matemática sobre n.
--    Base:  aInt (aNat 0) = aInt Cero = 0                                  (aNat.1, aInt.1)
--    Paso:  HI: aInt (aNat n) = n, con n ≥ 0.  Como n + 1 > 0:
--           aInt (aNat (n + 1)) = aInt (Suc (aNat n))                       (aNat.2)
--                               = 1 + aInt (aNat n)                         (aInt.2)
--                               = 1 + n                                     (HI)
--    Y si n < 0, aInt (aNat n) = aInt Cero = 0.  En resumen: aInt (aNat n) = máx(n, 0) para todo entero n.
--
--  Consecuencia: aNat (restringida a n ≥ 0) y aInt son inversas una de la otra, así que Nat y {n ∈ Int : n ≥ 0} se corresponden uno a uno.
--  Por eso, en las pruebas, un resultado sobre Nat se puede comparar con la aritmética de Int. De paso, aNat es inyectiva en n ≥ 0: si aNat n = aNat k, aplicando aInt queda n = k.
--
--  Notita: aInt devuelve un Int, que tiene un máximo (maxBound); un natural con más Suc que eso no cabe en la memoria, así que en la práctica no hay desbordamiento.
--
--  Traza:
--    aNat 3 = Suc (aNat 2) = Suc (Suc (aNat 1)) = Suc (Suc (Suc (aNat 0))) = Suc (Suc (Suc Cero))
--    aInt (Suc (Suc Cero)) = 1 + aInt (Suc Cero) = 1 + (1 + aInt Cero) = 1 + (1 + 0) = 2

data Nat = Cero | Suc Nat deriving (Show, Eq)

aNat :: Int -> Nat
aNat n
  | n <= 0    = Cero
  | otherwise = Suc (aNat (n - 1))

aInt :: Nat -> Int
aInt Cero    = 0
aInt (Suc m) = 1 + aInt m

ejercicio01 :: IO Bool
ejercicio01 = do
  titulo "EJERCICIO 01 — Definición del tipo inductivo Nat y conversiones"
  putStrLn "  data Nat = Cero | Suc Nat deriving (Show, Eq)"
  putStrLn ""
  e1 <- ejemplos
          [ ("aNat 3",    aNat 3,    Suc (Suc (Suc Cero)))
          , ("aNat (-2)", aNat (-2), Cero)
          , ("aNat 0",    aNat 0,    Cero)
          ]
  e2 <- ejemplos
          [ ("aInt (Suc (Suc Cero))", aInt (Suc (Suc Cero)), 2)
          , ("aInt Cero",             aInt Cero,             0)
          , ("aInt (aNat 25)",        aInt (aNat 25),        25)
          ]
  putStrLn ""
  putStrLn "Pruebas automáticas (los naturales se construyen directamente con Cero y Suc, sin aNat):"
  let nats    = naturalesHasta 500
      enteros = [-100 .. 500]
  ps <- verificaTodas
    [ ( "aNat k = Suc^k Cero para k = 0, …, 500 (cada natural de la lista tiene un Suc más que el anterior)"
      , and [aNat k == m | (k, m) <- zip [0 ..] nats] )
    , ( "aInt (Suc^k Cero) = k para k = 0, …, 500 (aInt cuenta los Suc)"
      , and [aInt m == k | (k, m) <- zip [0 ..] nats] )
    , ( "C1  aInt m ≥ 0 para los " ++ show (length nats) ++ " naturales Cero, Suc Cero, …, Suc^500 Cero"
      , and [aInt m >= 0 | m <- nats] )
    , ( "C2  aNat (aInt m) = m para esos mismos naturales"
      , and [aNat (aInt m) == m | m <- nats] )
    , ( "C3  aInt (aNat n) = máx(n, 0) para los " ++ show (length enteros) ++ " enteros n = -100, …, 500"
      , and [aInt (aNat n) == max n 0 | n <- enteros] )
    , ( "aNat es inyectiva en n ≥ 0: aNat n = aNat k ⇔ n = k (n, k = 0, …, 40)"
      , and [(aNat n == aNat k) == (n == k) | n <- [0 .. 40], k <- [0 .. 40]] )
    ]
  return (e1 && e2 && ps)

-- ========================================================
--  02.- Operaciones aritméticas por recursión estructural.
-- ========================================================
--
--  Las cuatro operaciones se definen sobre Nat con coincidencia de patrones. Cada sección trae la definición (con sus ecuaciones numeradas), la terminación, el costo, una traza y las propiedades que se demuestran por inducción; cada demostración sólo usa ecuaciones y propiedades que aparecen antes.
--  Las propiedades de corrección (S1, M1, D1, H1, que comparan con la aritmética de ℕ) se verifican en las pruebas de este ejercicio; las demás, en la sección "Propiedades" (más abajo).
--
--  Costo: cuento cuántas veces se aplica una ecuación de las definiciones, que es lo que muestra la evaluación paso a paso que imprime el programa.

-- ----------------------------------------------
--  i. suma: recursión sobre el primer argumento.
-- ----------------------------------------------
--
--  Especificación: |suma n m| = |n| + |m|.
--
--  Definición recursiva (sobre el primer argumento):
--    caso base       suma Cero    m = m                        (suma.1)
--    caso recursivo  suma (Suc n) m = Suc (suma n m)           (suma.2)
--  Idea: n + m se obtiene pasando los Suc de n, uno por uno, encima de m.
--
--  Terminación: el primer argumento pierde un Suc en cada llamada; el segundo no cambia.
--  Costo: si T(n) es el número de pasos de suma n m, T(Cero) = 1 (suma.1) y T(Suc n) = 1 + T(n) (suma.2 y luego lo que falte de suma n m); por inducción, T(n) = |n| + 1. No depende de m.
--
--  Traza:
--    suma (Suc (Suc Cero)) (Suc (Suc (Suc Cero)))
--      = Suc (suma (Suc Cero) (Suc (Suc (Suc Cero))))             (suma.2)
--      = Suc (Suc (suma Cero (Suc (Suc (Suc Cero)))))             (suma.2)
--      = Suc (Suc (Suc (Suc (Suc Cero))))                         (suma.1)      o sea 2 + 3 = 5.
--
--  Propiedades (inducción estructural sobre la primera variable):
--
--  S1 (corrección).  aInt (suma n m) = aInt n + aInt m.
--    Base:  aInt (suma Cero m) = aInt m = 0 + aInt m = aInt Cero + aInt m                (suma.1, aInt.1)
--    Paso:  aInt (suma (Suc n) m) = aInt (Suc (suma n m))                                 (suma.2)
--                                 = 1 + aInt (suma n m)                                   (aInt.2)
--                                 = 1 + (aInt n + aInt m)                                 (HI)
--                                 = (1 + aInt n) + aInt m = aInt (Suc n) + aInt m         (aInt.2)
--
--  S2 (neutro por la derecha).  suma n Cero = n.   (Por la izquierda es justo (suma.1).)
--    Base:  suma Cero Cero = Cero                                                         (suma.1)
--    Paso:  suma (Suc n) Cero = Suc (suma n Cero) = Suc n                                 (suma.2, HI)
--
--  S3 (sucesor en el segundo argumento).  suma n (Suc m) = Suc (suma n m).
--    Base:  suma Cero (Suc m) = Suc m = Suc (suma Cero m)                                 (suma.1 dos veces)
--    Paso:  suma (Suc n) (Suc m) = Suc (suma n (Suc m))                                   (suma.2)
--                                = Suc (Suc (suma n m))                                   (HI)
--                                = Suc (suma (Suc n) m)                                   (suma.2)
--
--  S4 (conmutatividad).  suma n m = suma m n.
--    Base:  suma Cero m = m = suma m Cero                                                 (suma.1, S2)
--    Paso:  suma (Suc n) m = Suc (suma n m)                                               (suma.2)
--                          = Suc (suma m n)                                               (HI)
--                          = suma m (Suc n)                                               (S3)
--
--  S5 (asociatividad).  suma (suma a b) c = suma a (suma b c).
--    Base:  los dos lados valen suma b c                                                  (suma.1)
--    Paso:  suma (suma (Suc a) b) c = suma (Suc (suma a b)) c                             (suma.2)
--                                   = Suc (suma (suma a b) c)                             (suma.2)
--                                   = Suc (suma a (suma b c))                             (HI)
--                                   = suma (Suc a) (suma b c)                             (suma.2)
--
--  Notita: S2 y S3 no salen directo de la definición porque suma hace recursión sobre el primer argumento y "no sabe nada" del segundo; por eso necesitan su propia inducción, y la conmutatividad (S4) se apoya en las dos.

suma :: Nat -> Nat -> Nat
suma Cero    m = m
suma (Suc n) m = Suc (suma n m)

-- ---------------------------------------------
--  ii. mult: multiplicación apoyándose de suma.
-- ---------------------------------------------
--
--  Especificación: |mult n m| = |n| · |m|.
--
--  Definición recursiva (sobre el primer argumento):
--    caso base       mult Cero    m = Cero                     (mult.1)
--    caso recursivo  mult (Suc n) m = suma m (mult n m)        (mult.2)
--  Idea: (n + 1) · m = m + n · m; multiplicar es sumar m tantas veces como Suc tenga n.
--
--  Terminación: el primer argumento pierde un Suc en cada llamada, y suma termina (sección i).
--  Costo: cada (mult.2) va seguido de una suma de m, que cuesta |m| + 1. Así T(Cero) = 1 y T(Suc n) = 1 + (|m| + 1) + T(n); por inducción, T(n) = |n| · (|m| + 2) + 1.
--  Notita: pongo m como primer argumento de suma a propósito. suma recorre su primer argumento, así que suma m (mult n m) cuesta |m| + 1 pasos; en cambio suma (mult n m) m recorrería todo el acumulador (que va creciendo) y el costo total sería del orden de |n|² · |m|.
--
--  Traza (agrupando los pasos de cada suma):
--    mult (Suc (Suc Cero)) (Suc (Suc Cero))
--      = suma (Suc (Suc Cero)) (mult (Suc Cero) (Suc (Suc Cero)))          (mult.2)
--      = Suc (Suc (mult (Suc Cero) (Suc (Suc Cero))))                      (suma.2, suma.2, suma.1)
--      = Suc (Suc (suma (Suc (Suc Cero)) (mult Cero (Suc (Suc Cero)))))    (mult.2)
--      = Suc (Suc (Suc (Suc (mult Cero (Suc (Suc Cero))))))                (suma.2, suma.2, suma.1)
--      = Suc (Suc (Suc (Suc Cero)))                                        (mult.1)      o sea 2 · 2 = 4, en 2 · (2 + 2) + 1 = 9 pasos.
--
--  Propiedades (inducción estructural sobre la primera variable):
--
--  M1 (corrección).  aInt (mult n m) = aInt n · aInt m.
--    Base:  aInt (mult Cero m) = aInt Cero = 0 = 0 · aInt m                               (mult.1, aInt.1)
--    Paso:  aInt (mult (Suc n) m) = aInt (suma m (mult n m))                              (mult.2)
--                                 = aInt m + aInt (mult n m)                              (S1)
--                                 = aInt m + aInt n · aInt m                              (HI)
--                                 = (1 + aInt n) · aInt m = aInt (Suc n) · aInt m         (aInt.2)
--
--  M2 (Cero absorbe por la derecha).  mult n Cero = Cero.
--    Base:  mult Cero Cero = Cero                                                         (mult.1)
--    Paso:  mult (Suc n) Cero = suma Cero (mult n Cero) = mult n Cero = Cero              (mult.2, suma.1, HI)
--
--  M3 (sucesor en el segundo argumento).  mult n (Suc m) = suma n (mult n m).
--    Base:  los dos lados valen Cero                                                      (mult.1, suma.1, mult.1)
--    Paso:  mult (Suc n) (Suc m) = suma (Suc m) (mult n (Suc m))                          (mult.2)
--                                = Suc (suma m (mult n (Suc m)))                          (suma.2)
--                                = Suc (suma m (suma n (mult n m)))                       (HI)
--                                = Suc (suma (suma m n) (mult n m))                       (S5)
--                                = Suc (suma (suma n m) (mult n m))                       (S4)
--                                = Suc (suma n (suma m (mult n m)))                       (S5)
--                                = Suc (suma n (mult (Suc n) m))                          (mult.2)
--                                = suma (Suc n) (mult (Suc n) m)                          (suma.2)
--
--  M4 (conmutatividad).  mult n m = mult m n.
--    Base:  mult Cero m = Cero = mult m Cero                                              (mult.1, M2)
--    Paso:  mult (Suc n) m = suma m (mult n m)                                            (mult.2)
--                          = suma m (mult m n)                                            (HI)
--                          = mult m (Suc n)                                               (M3)
--
--  M5 (distributividad).  mult (suma a b) c = suma (mult a c) (mult b c).
--    Base:  los dos lados valen mult b c                                                  (suma.1; mult.1 y suma.1)
--    Paso:  mult (suma (Suc a) b) c = mult (Suc (suma a b)) c                             (suma.2)
--                                   = suma c (mult (suma a b) c)                          (mult.2)
--                                   = suma c (suma (mult a c) (mult b c))                 (HI)
--                                   = suma (suma c (mult a c)) (mult b c)                 (S5)
--                                   = suma (mult (Suc a) c) (mult b c)                    (mult.2)
--
--  M6 (asociatividad).  mult (mult a b) c = mult a (mult b c).
--    Base:  los dos lados valen Cero                                                      (mult.1)
--    Paso:  mult (mult (Suc a) b) c = mult (suma b (mult a b)) c                          (mult.2)
--                                   = suma (mult b c) (mult (mult a b) c)                 (M5)
--                                   = suma (mult b c) (mult a (mult b c))                 (HI)
--                                   = mult (Suc a) (mult b c)                             (mult.2)
--
--  M7 (uno es neutro).  Con uno = Suc Cero:  mult uno n = n  y  mult n uno = n.   (No hace falta inducción nueva.)
--    mult (Suc Cero) n = suma n (mult Cero n) = suma n Cero = n                           (mult.2, mult.1, S2)
--    mult n (Suc Cero) = mult (Suc Cero) n = n                                            (M4)

mult :: Nat -> Nat -> Nat
mult Cero    _ = Cero
mult (Suc n) m = suma m (mult n m)

-- Constantes que aparecen en las propiedades M7 y D3.
uno, dos :: Nat
uno = Suc Cero
dos = Suc uno

-- ---------------------------------------
--  iii. doble: 2n definido como suma n n.
-- ---------------------------------------
--
--  Especificación: |doble n| = 2 · |n|.
--
--  Definición (la que pide el enunciado):
--    doble n = suma n n                                                    (doble)
--  doble no se llama a sí misma: la recursión estructural la hace suma, sobre su primer argumento.
--
--  Notita: con base en las instrucciones entiendo que doble debe quedar definida como suma n n, y así la dejo. Como las instrucciones generales también piden que las operaciones sobre Nat se hagan por coincidencia de patrones y recursión estructural, agrego la versión directa, dobleEstructural (cada Suc de n se vuelve dos Suc), y demuestro en D2 que las dos son la misma función:
--    caso base       dobleEstructural Cero    = Cero                              (dobleE.1)
--    caso recursivo  dobleEstructural (Suc n) = Suc (Suc (dobleEstructural n))     (dobleE.2)
--
--  Terminación: doble termina porque suma termina; dobleEstructural quita un Suc en cada llamada.
--  Costo: doble n cuesta 1 + (|n| + 1) = |n| + 2 pasos (la ecuación (doble) y la suma de n).
--
--  Traza:
--    doble (Suc (Suc Cero))
--      = suma (Suc (Suc Cero)) (Suc (Suc Cero))                   (doble)
--      = Suc (suma (Suc Cero) (Suc (Suc Cero)))                   (suma.2)
--      = Suc (Suc (suma Cero (Suc (Suc Cero))))                   (suma.2)
--      = Suc (Suc (Suc (Suc Cero)))                               (suma.1)      o sea 2 · 2 = 4.
--
--  Propiedades:
--
--  D1 (corrección).  aInt (doble n) = 2 · aInt n.   (No hace falta inducción nueva: es S1 con m = n.)
--    aInt (doble n) = aInt (suma n n) = aInt n + aInt n = 2 · aInt n                      (doble, S1)
--
--  D2 (la versión estructural es la misma función).  doble n = dobleEstructural n.
--    Primero, doble cumple las mismas dos ecuaciones que dobleEstructural:
--      doble Cero    = suma Cero Cero = Cero                                              (doble, suma.1)
--      doble (Suc n) = suma (Suc n) (Suc n)                                               (doble)
--                    = Suc (suma n (Suc n))                                               (suma.2)
--                    = Suc (Suc (suma n n))                                               (S3)
--                    = Suc (Suc (doble n))                                                (doble)
--    Luego, por inducción estructural sobre n:
--    Base:  doble Cero = Cero = dobleEstructural Cero                                     (dobleE.1)
--    Paso:  doble (Suc n) = Suc (Suc (doble n))                                           (lo anterior)
--                         = Suc (Suc (dobleEstructural n))                                (HI)
--                         = dobleEstructural (Suc n)                                      (dobleE.2)
--
--  D3 (doble es multiplicar por dos).  Con dos = Suc (Suc Cero):  doble n = mult dos n.   (Sin inducción nueva.)
--    mult (Suc (Suc Cero)) n = suma n (mult (Suc Cero) n) = suma n n = doble n            (mult.2, M7, doble)
--
--  D4 (doble distribuye sobre la suma).  doble (suma a b) = suma (doble a) (doble b).   (Sin inducción nueva.)
--    doble (suma a b) = mult dos (suma a b)                                               (D3)
--                     = mult (suma a b) dos                                               (M4)
--                     = suma (mult a dos) (mult b dos)                                    (M5)
--                     = suma (mult dos a) (mult dos b)                                    (M4 dos veces)
--                     = suma (doble a) (doble b)                                          (D3 dos veces)

doble :: Nat -> Nat
doble n = suma n n

dobleEstructural :: Nat -> Nat
dobleEstructural Cero    = Cero
dobleEstructural (Suc n) = Suc (Suc (dobleEstructural n))

-- ------------------------------------------
--  iv. sumaHasta: la suma 0 + 1 + 2 + … + n.
-- ------------------------------------------
--
--  Especificación: |sumaHasta n| = Σ_{i=0}^{|n|} i = 0 + 1 + … + |n|.
--
--  Definición recursiva (sobre n):
--    caso base       sumaHasta Cero    = Cero                              (sumaHasta.1)
--    caso recursivo  sumaHasta (Suc n) = suma (Suc n) (sumaHasta n)        (sumaHasta.2)
--  Idea: Σ_{i=0}^{0} i = 0   y   Σ_{i=0}^{n+1} i = (n + 1) + Σ_{i=0}^{n} i.
--
--  Terminación: la llamada recursiva es sobre n, el subtérmino de Suc n, y suma termina.
--  Costo: T(Cero) = 1 y T(Suc n) = 1 + (|n| + 2) + T(n)  (la ecuación (sumaHasta.2) y la suma de Suc n, que cuesta |Suc n| + 1). Resolviendo, T(n) = (|n|² + 5|n|)/2 + 1: es cuadrático.
--  Notita: igual que en mult, Suc n va como primer argumento de suma a propósito: así cada paso recorre sólo |n| + 1 Suc. Con suma (sumaHasta n) (Suc n) se recorrería la suma acumulada (del orden de |n|²/2 Suc) y el costo total sería cúbico.
--
--  Traza (agrupando los pasos de cada suma):
--    sumaHasta (Suc (Suc Cero))
--      = suma (Suc (Suc Cero)) (sumaHasta (Suc Cero))             (sumaHasta.2)
--      = Suc (Suc (sumaHasta (Suc Cero)))                         (suma.2, suma.2, suma.1)
--      = Suc (Suc (suma (Suc Cero) (sumaHasta Cero)))             (sumaHasta.2)
--      = Suc (Suc (Suc (sumaHasta Cero)))                         (suma.2, suma.1)
--      = Suc (Suc (Suc Cero))                                     (sumaHasta.1)      o sea 2 + 1 + 0 = 3.
--
--  Propiedades (inducción estructural sobre n):
--
--  H1 (corrección).  aInt (sumaHasta n) = Σ_{i=0}^{aInt n} i.
--    Base:  aInt (sumaHasta Cero) = aInt Cero = 0 = Σ_{i=0}^{0} i                          (sumaHasta.1, aInt.1)
--    Paso:  aInt (sumaHasta (Suc n)) = aInt (suma (Suc n) (sumaHasta n))                   (sumaHasta.2)
--                                    = aInt (Suc n) + aInt (sumaHasta n)                   (S1)
--                                    = (aInt n + 1) + Σ_{i=0}^{aInt n} i                   (aInt.2, HI)
--                                    = Σ_{i=0}^{aInt n + 1} i = Σ_{i=0}^{aInt (Suc n)} i    (aInt.2)
--
--  H2 (fórmula de Gauss, dentro de Nat).  doble (sumaHasta n) = mult n (Suc n).
--    Base:  doble (sumaHasta Cero) = doble Cero = Cero   y   mult Cero (Suc Cero) = Cero.  (sumaHasta.1, D2, mult.1)
--    Paso:  doble (sumaHasta (Suc n)) = doble (suma (Suc n) (sumaHasta n))                 (sumaHasta.2)
--                                     = suma (doble (Suc n)) (doble (sumaHasta n))         (D4)
--                                     = suma (doble (Suc n)) (mult n (Suc n))              (HI)
--           y, por otro lado,
--           mult (Suc n) (Suc (Suc n)) = mult (Suc (Suc n)) (Suc n)                        (M4)
--                                      = suma (Suc n) (mult (Suc n) (Suc n))               (mult.2)
--                                      = suma (Suc n) (suma (Suc n) (mult n (Suc n)))      (mult.2)
--                                      = suma (suma (Suc n) (Suc n)) (mult n (Suc n))      (S5)
--                                      = suma (doble (Suc n)) (mult n (Suc n))             (doble)
--           Los dos lados coinciden.
--
--  H3 (forma cerrada).  aInt (sumaHasta n) = aInt n · (aInt n + 1) / 2.
--    Aplicando aInt a los dos lados de H2:  2 · aInt (sumaHasta n) = aInt n · (aInt n + 1)  (D1, M1, aInt.2)
--    y se divide entre 2 (la división es exacta porque el lado izquierdo es par). Junto con H1, es la fórmula de Gauss: 0 + 1 + … + n = n (n + 1) / 2.
--    Ejemplito: sumaHasta (aNat 4) representa a 0 + 1 + 2 + 3 + 4 = 10 = 4 · 5 / 2.

sumaHasta :: Nat -> Nat
sumaHasta Cero    = Cero
sumaHasta (Suc n) = suma (Suc n) (sumaHasta n)

-- ------------------------------------------------------------
--  Evaluación paso a paso (para ver la recursión estructural).
-- ------------------------------------------------------------
--
--  Para mostrar cómo se calcula cada operación, represento las expresiones todavía sin evaluar con el tipo Expr y aplico las ecuaciones de las definiciones una por una, anotando cuál se usó (como las derivaciones de la práctica 1).
--  En cada paso se reescribe la operación pendiente más externa y a la izquierda; si el argumento que decide qué ecuación usar todavía no empieza con Cero o con Suc, primero se da un paso dentro de él (es el orden de la evaluación perezosa: de afuera hacia adentro y de izquierda a derecha).
--  Las trazas parten de numerales (Suc … Cero), así que repetir un argumento (como m en (mult.2) o n en (doble)) nunca repite trabajo.
--  Esto es sólo para mostrar el proceso; las pruebas comprueban que la traza llega al mismo valor que suma, mult, doble y sumaHasta, y que el número de pasos es el costo calculado en cada sección.

-- Una expresión sobre Nat todavía sin evaluar: ECero y ESuc son los constructores; las demás, operaciones pendientes.
data Expr = ECero
          | ESuc Expr
          | ESuma Expr Expr
          | EMult Expr Expr
          | EDoble Expr
          | ESumaHasta Expr

-- La expresión de un natural ya construido (un numeral Suc … Cero).
deNat :: Nat -> Expr
deNat Cero    = ECero
deNat (Suc n) = ESuc (deNat n)

-- El numeral del entero k (para escribir los ejemplos más corto).
numeral :: Int -> Expr
numeral k = deNat (aNat k)

-- El natural que representa una expresión sin operaciones pendientes (Nothing si todavía le quedan).
aValor :: Expr -> Maybe Nat
aValor ECero    = Just Cero
aValor (ESuc e) = fmap Suc (aValor e)
aValor _        = Nothing

-- Un paso: aplica UNA ecuación y devuelve la expresión nueva junto con el nombre de la ecuación. Nothing significa que ya no hay nada que evaluar.
paso :: Expr -> Maybe (Expr, String)
paso ECero                 = Nothing
paso (ESuc e)              = dentroDe ESuc (paso e)
paso (ESuma ECero m)       = Just (m, "suma.1")
paso (ESuma (ESuc n) m)    = Just (ESuc (ESuma n m), "suma.2")
paso (ESuma n m)           = dentroDe (\n' -> ESuma n' m) (paso n)
paso (EMult ECero _)       = Just (ECero, "mult.1")
paso (EMult (ESuc n) m)    = Just (ESuma m (EMult n m), "mult.2")
paso (EMult n m)           = dentroDe (\n' -> EMult n' m) (paso n)
paso (EDoble n)            = Just (ESuma n n, "doble")
paso (ESumaHasta ECero)    = Just (ECero, "sumaHasta.1")
paso (ESumaHasta (ESuc n)) = Just (ESuma (ESuc n) (ESumaHasta n), "sumaHasta.2")
paso (ESumaHasta n)        = dentroDe ESumaHasta (paso n)

-- Pone el resultado de un paso dado dentro de un argumento en su contexto c.
dentroDe :: (Expr -> Expr) -> Maybe (Expr, String) -> Maybe (Expr, String)
dentroDe c = fmap (\(e, ecuacion) -> (c e, ecuacion))

-- Todos los pasos de la evaluación, en orden, cada uno con la ecuación usada.
traza :: Expr -> [(Expr, String)]
traza e =
  case paso e of
    Nothing             -> []
    Just (e', ecuacion) -> (e', ecuacion) : traza e'

-- (el natural al que se llega, el número de pasos).
evalua :: Expr -> (Maybe Nat, Int)
evalua e = (aValor ultima, length pasos)
  where
    pasos  = traza e
    ultima = if null pasos then e else fst (last pasos)

-- Una expresión escrita como en Haskell: los argumentos compuestos van entre paréntesis (así un numeral se ve igual que con show).
muestraExpr :: Expr -> String
muestraExpr ECero          = "Cero"
muestraExpr (ESuc e)       = "Suc " ++ argumento e
muestraExpr (ESuma a b)    = "suma " ++ argumento a ++ " " ++ argumento b
muestraExpr (EMult a b)    = "mult " ++ argumento a ++ " " ++ argumento b
muestraExpr (EDoble a)     = "doble " ++ argumento a
muestraExpr (ESumaHasta a) = "sumaHasta " ++ argumento a

argumento :: Expr -> String
argumento ECero = "Cero"
argumento e     = "(" ++ muestraExpr e ++ ")"

-- Imprime la evaluación paso a paso (con la ecuación de cada paso), el número de pasos y el natural al que se llega.
muestraTraza :: String -> Expr -> IO ()
muestraTraza costo e = do
  let pasos          = traza e
      textos         = [muestraExpr e' | (e', _) <- pasos]
      ancho          = maximum (0 : map length textos)
      (valor, total) = evalua e
  putStrLn "  Evaluación paso a paso:"
  putStrLn ("    " ++ muestraExpr e)
  mapM_ (\(txt, (_, ecuacion)) -> putStrLn ("      = " ++ rellena ancho txt ++ "   (" ++ ecuacion ++ ")"))
        (zip textos pasos)
  putStrLn ("    " ++ show total ++ " pasos = " ++ costo ++ ";  el resultado representa al "
            ++ maybe "?" (show . aInt) valor)

-- Encabezado de una operación con sus ecuaciones.
ecuaciones :: String -> [String] -> IO ()
ecuaciones encabezado eqs = do
  putStrLn encabezado
  mapM_ (putStrLn . ("    " ++)) eqs

ejercicio02 :: IO Bool
ejercicio02 = do
  titulo "EJERCICIO 02 — Operaciones aritméticas por recursión estructural"
  ecuaciones "i. suma — recursión sobre el primer argumento:"
    [ "(suma.1)       suma Cero    m = m"
    , "(suma.2)       suma (Suc n) m = Suc (suma n m)" ]
  e1 <- ejemplos
          [ ("aInt (suma (aNat 2) (aNat 3))", aInt (suma (aNat 2) (aNat 3)), 5)
          , ("aInt (suma Cero (aNat 7))",     aInt (suma Cero (aNat 7)),     7)
          , ("aInt (suma (aNat 7) Cero)",     aInt (suma (aNat 7) Cero),     7)
          ]
  muestraTraza "|n| + 1 con |n| = 2" (ESuma (numeral 2) (numeral 3))
  putStrLn ""
  ecuaciones "ii. mult — apoyándose de suma:"
    [ "(mult.1)       mult Cero    m = Cero"
    , "(mult.2)       mult (Suc n) m = suma m (mult n m)" ]
  e2 <- ejemplos
          [ ("aInt (mult (aNat 3) (aNat 4))", aInt (mult (aNat 3) (aNat 4)), 12)
          , ("aInt (mult (aNat 5) Cero)",     aInt (mult (aNat 5) Cero),     0)
          , ("aInt (mult (aNat 1) (aNat 9))", aInt (mult (aNat 1) (aNat 9)), 9)
          ]
  muestraTraza "|n| · (|m| + 2) + 1 con |n| = |m| = 2" (EMult (numeral 2) (numeral 2))
  putStrLn ""
  ecuaciones "iii. doble — 2n definido como suma n n (y su versión estructural):"
    [ "(doble)        doble n = suma n n"
    , "(dobleE.1)     dobleEstructural Cero    = Cero"
    , "(dobleE.2)     dobleEstructural (Suc n) = Suc (Suc (dobleEstructural n))" ]
  e3 <- ejemplos
          [ ("aInt (doble (aNat 4))",            aInt (doble (aNat 4)),            8)
          , ("aInt (doble Cero)",                aInt (doble Cero),                0)
          , ("aInt (dobleEstructural (aNat 4))", aInt (dobleEstructural (aNat 4)), 8)
          ]
  muestraTraza "|n| + 2 con |n| = 2" (EDoble (numeral 2))
  putStrLn ""
  ecuaciones "iv. sumaHasta — la suma 0 + 1 + … + n:"
    [ "(sumaHasta.1)  sumaHasta Cero    = Cero"
    , "(sumaHasta.2)  sumaHasta (Suc n) = suma (Suc n) (sumaHasta n)" ]
  e4 <- ejemplos
          [ ("aInt (sumaHasta (aNat 4))",   aInt (sumaHasta (aNat 4)),   10)
          , ("aInt (sumaHasta Cero)",       aInt (sumaHasta Cero),       0)
          , ("aInt (sumaHasta (aNat 100))", aInt (sumaHasta (aNat 100)), 5050)
          ]
  muestraTraza "(|n|² + 5|n|)/2 + 1 con |n| = 3" (ESumaHasta (numeral 3))
  putStrLn ""
  putStrLn "Pruebas automáticas (contra la aritmética de Int, que por C2 y C3 es una copia fiel de Nat):"
  let ns     = naturalesHasta 40
      pares  = [(n, m) | n <- ns, m <- ns]
      chicos = naturalesHasta 12
      paresChicos = [(n, m) | n <- chicos, m <- chicos]
  ps <- verificaTodas
    [ ( "S1  aInt (suma n m) = aInt n + aInt m en los " ++ show (length pares) ++ " pares con n, m ≤ 40"
      , and [aInt (suma n m) == aInt n + aInt m | (n, m) <- pares] )
    , ( "M1  aInt (mult n m) = aInt n · aInt m en esos mismos pares"
      , and [aInt (mult n m) == aInt n * aInt m | (n, m) <- pares] )
    , ( "D1  aInt (doble n) = 2 · aInt n para n ≤ 300"
      , and [aInt (doble n) == 2 * aInt n | n <- naturalesHasta 300] )
    , ( "H1  aInt (sumaHasta n) = 0 + 1 + … + aInt n para n ≤ 150"
      , and [aInt (sumaHasta n) == sum [0 .. aInt n] | n <- naturalesHasta 150] )
    , ( "paso a paso, suma n m llega a suma n m en |n| + 1 pasos (" ++ show (length paresChicos) ++ " pares con n, m ≤ 12)"
      , and [ evalua (ESuma (deNat n) (deNat m)) == (Just (suma n m), aInt n + 1)
            | (n, m) <- paresChicos ] )
    , ( "paso a paso, mult n m llega a mult n m en |n| · (|m| + 2) + 1 pasos (mismos pares)"
      , and [ evalua (EMult (deNat n) (deNat m)) == (Just (mult n m), aInt n * (aInt m + 2) + 1)
            | (n, m) <- paresChicos ] )
    , ( "paso a paso, doble n llega a doble n en |n| + 2 pasos (n ≤ 40)"
      , and [evalua (EDoble (deNat n)) == (Just (doble n), aInt n + 2) | n <- ns] )
    , ( "paso a paso, sumaHasta n llega a sumaHasta n en (|n|² + 5|n|)/2 + 1 pasos (n ≤ 40)"
      , and [ evalua (ESumaHasta (deNat n)) == (Just (sumaHasta n), (k * k + 5 * k) `div` 2 + 1)
            | n <- ns, let k = aInt n ] )
    ]
  return (and [e1, e2, e3, e4, ps])

-- ==============================================================
--  Propiedades demostradas por inducción: verificación empírica.
-- ==============================================================
--
--  Las demostraciones están en los comentarios del ejercicio 02 (S2–S5, M2–M7, D2–D4, H2–H3). Las de las conversiones (C1–C3) y las de corrección (S1, M1, D1, H1) ya se verifican en las pruebas de cada ejercicio.
--  Aquí cada propiedad se comprueba directamente en Nat, con la igualdad derivada de Eq y sin pasar por Int (salvo H3, que es una igualdad entre enteros), en todos los casos hasta una cota.
--
--  Notita: las cotas son chicas porque un natural de Peano ocupa memoria proporcional a su valor y mult y sumaHasta tienen costo cuadrático; aun así son miles de casos.

propiedades :: IO Bool
propiedades = do
  titulo "PROPIEDADES — Demostradas por inducción, verificadas empíricamente"
  let ns     = naturalesHasta 100
      ps     = naturalesHasta 30
      pares  = [(n, m) | n <- ps, m <- ps]
      ts     = naturalesHasta 10
      ternas = [(a, b, c) | a <- ts, b <- ts, c <- ts]
      linea  = conPuntos 33
  putStrLn "Cada propiedad se demostró en los comentarios del código; aquí se comprueba en Nat (con la"
  putStrLn "igualdad de Eq) en todos los casos hasta una cota:"
  putStrLn ("  los " ++ show (length ns) ++ " naturales con n ≤ 100, los " ++ show (length pares)
            ++ " pares con n, m ≤ 30 y las " ++ show (length ternas) ++ " ternas con a, b, c ≤ 10.")
  putStrLn ""
  putStrLn "Suma:"
  rS <- verificaTodas
    [ ( linea "S2 neutro por la derecha" "suma n Cero = n"
      , and [suma n Cero == n | n <- ns] )
    , ( linea "S3 sucesor en el 2.º argumento" "suma n (Suc m) = Suc (suma n m)"
      , and [suma n (Suc m) == Suc (suma n m) | (n, m) <- pares] )
    , ( linea "S4 conmutatividad" "suma n m = suma m n"
      , and [suma n m == suma m n | (n, m) <- pares] )
    , ( linea "S5 asociatividad" "suma (suma a b) c = suma a (suma b c)"
      , and [suma (suma a b) c == suma a (suma b c) | (a, b, c) <- ternas] )
    ]
  putStrLn ""
  putStrLn "Multiplicación:"
  rM <- verificaTodas
    [ ( linea "M2 Cero absorbe por la derecha" "mult n Cero = Cero"
      , and [mult n Cero == Cero | n <- ns] )
    , ( linea "M3 sucesor en el 2.º argumento" "mult n (Suc m) = suma n (mult n m)"
      , and [mult n (Suc m) == suma n (mult n m) | (n, m) <- pares] )
    , ( linea "M4 conmutatividad" "mult n m = mult m n"
      , and [mult n m == mult m n | (n, m) <- pares] )
    , ( linea "M5 distributividad" "mult (suma a b) c = suma (mult a c) (mult b c)"
      , and [mult (suma a b) c == suma (mult a c) (mult b c) | (a, b, c) <- ternas] )
    , ( linea "M6 asociatividad" "mult (mult a b) c = mult a (mult b c)"
      , and [mult (mult a b) c == mult a (mult b c) | (a, b, c) <- ternas] )
    , ( linea "M7 uno es neutro" "mult uno n = n = mult n uno"
      , and [mult uno n == n && mult n uno == n | n <- ns] )
    ]
  putStrLn ""
  putStrLn "Doble:"
  rD <- verificaTodas
    [ ( linea "D2 versión estructural" "doble n = dobleEstructural n"
      , and [doble n == dobleEstructural n | n <- ns] )
    , ( linea "D3 multiplicar por dos" "doble n = mult dos n"
      , and [doble n == mult dos n | n <- ns] )
    , ( linea "D4 distribuye sobre la suma" "doble (suma n m) = suma (doble n) (doble m)"
      , and [doble (suma n m) == suma (doble n) (doble m) | (n, m) <- pares] )
    ]
  putStrLn ""
  putStrLn "Suma hasta n:"
  rH <- verificaTodas
    [ ( linea "H2 Gauss, dentro de Nat" "doble (sumaHasta n) = mult n (Suc n)"
      , and [doble (sumaHasta n) == mult n (Suc n) | n <- ns] )
    , ( linea "H3 forma cerrada (en Int)" "aInt (sumaHasta n) = |n| · (|n| + 1) / 2"
      , and [aInt (sumaHasta n) == aInt n * (aInt n + 1) `div` 2 | n <- ns] )
    ]
  return (and [rS, rM, rD, rH])

-- ========================
--  Programa listo k listo.
-- ========================

main :: IO ()
main = do
  hSetEncoding stdout utf8
  r01 <- ejercicio01
  r02 <- ejercicio02
  rPr <- propiedades
  titulo "RESUMEN"
  putStrLn ("  Ejercicio 01: " ++ estado r01)
  putStrLn ("  Ejercicio 02: " ++ estado r02)
  putStrLn ("  Propiedades:  " ++ estado rPr ++ "   (demostradas por inducción)")
  putStrLn ""
  putStrLn (if and [r01, r02, rPr]
              then "  TODAS LAS PRUEBAS PASARON ✓"
              else "  HAY PRUEBAS QUE FALLARON ✗")
