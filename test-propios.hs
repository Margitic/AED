import Test.HUnit
import Data.List
import Solucion
-- No está permitido agregar nuevos imports.

{--Dos funciones Auxiliares fueron agregadas
listaDuraciones que dada una agencia de viajes nos devuelve la lista de la duracion
de todos sus vuelos
y expectAgenciaProximity para poder comparar dos listas de agencia de viajes
despreciando un margen de error de los float --}
runTestPropios = runTestTT allTests

allTests = test [
    "vuelosValidos" ~: testsEjvuelosValidos,
    "ciudadesConectadas" ~: testsEjciudadesConectadas,
    "modernizarFlota" ~: testsEjmodernizarFlota,
    "ciudadMasConectada" ~: testsEjciudadMasConectada,
    "sePuedeLlegar" ~: testsEjsePuedeLlegar,
    "duracionDelCaminoMasRapido" ~: testsEjduracionDelCaminoMasRapido,
    "puedoVolverAOrigen" ~: testsEjpuedoVolverAOrigen
    ]
-- corregir los tests si es necesario con las funciones extras que se encuentran al final del archivo


testsEjvuelosValidos = test [
    "vuelos válido con un solo vuelo" ~: vuelosValidos [("BsAs", "Rosario", 5.0)] ~?= True,
    "vuelos validos con dos vuelos" ~: vuelosValidos [("BsAs","ROS",5.2),("COR","SAN",7.0)] ~?= True,
    "vuelos validos con tres vuelos" ~: vuelosValidos [("BsAs","ROS",5.2),("COR","SAN",7.0),("MEN","JUJ",8.3)] ~?= True,
    "vuelos no validos por origen y destino iguales" ~: vuelosValidos [("BsAs","BsAs",5.2)] ~?= False,
    "vuelos no validos por duracion cero" ~: vuelosValidos [("COR","SAN",0)] ~?= False,
    "vuelos no validos por vuelos iguales" ~: vuelosValidos [("BsAs","ROS",5.2),("COR","SAN",7.0),("COR","SAN",8.3)] ~?= False
    ]


testsEjciudadesConectadas :: Test
testsEjciudadesConectadas = test [
    "ciudad conectada con una sola ciudad" ~: ciudadesConectadas  [("BsAs", "Rosario", 5.0)] "Rosario" ~?= ["BsAs"],
    "ciudad conectada con dos ciudades" ~: expectPermutacion (ciudadesConectadas  [("BsAs", "Rosario", 5.0),("SAN", "Rosario", 7.0)] "Rosario") ["BsAs","SAN"],
    "ciudad conectada con tres ciudades" ~: expectPermutacion (ciudadesConectadas  [("BsAs", "Rosario", 5.0),("SAN", "Rosario", 7.0),("JUJ", "Rosario", 8.0)] "Rosario") ["BsAs","SAN","JUJ"],
    "ciudad sin conexiones" ~: ciudadesConectadas  [("BsAs", "Rosario", 5.0),("SAN", "Rosario", 7.0),("JUJ", "Rosario", 8.0)] "MEN" ~?= [],
    "ciudad conectada con tres ciudades con la ciudad siendo destino u origen" ~: expectPermutacion (ciudadesConectadas  [("BsAs", "Rosario", 5.0),("Rosario", "SAN", 7.0),("JUJ", "Rosario", 8.0)] "Rosario") ["BsAs","SAN","JUJ"]
    ]  

-- en modernizarflotas,como saber si estan las ciudades conectadas o no?, hay que usar una de las fuciones que nos dan abajo para aproximar los valores decimales
testsEjmodernizarFlota = test [
    "flota modernizada sin elementos" ~: modernizarFlota [] ~?= [],
    "flota modernizada con un vuelo" ~: modernizarFlota [("BsAs", "Rosario", 10.0)] ~?= [("BsAs", "Rosario", 9.0)],
    "flota modernizada con dos vuelos" ~: expectAgenciaProximity (modernizarFlota [("BsAs", "Rosario", 3.45),("BsAs", "SAN", 9.2)]) ([("BsAs", "Rosario", 3.105),("BsAs", "SAN", 8.28)]),
    "flota modernizada con tres vuelos" ~: expectAgenciaProximity (modernizarFlota [("Mendoza", "Rosario", 9.45), ("Córdoba", "Mendoza", 6.7), ("Mendoza", "Salta",5.33)]) ([("Mendoza", "Rosario", 8.505), ("Córdoba", "Mendoza", 6.03), ("Mendoza", "Salta",4.797)])
    ]


testsEjciudadMasConectada = test [
    "la ciudad mas conectada aparece dos veces" ~: ciudadMasConectada [("BsAs", "Rosario", 2.0), ("Rosario", "Córdoba", 7.0)] ~?= "Rosario",
    "la ciudad mas conectada aparece mas de dos veces" ~: ciudadMasConectada [("Mendoza", "Rosario", 9.4), ("Córdoba", "Mendoza", 6.7), ("Mendoza", "Salta",2.2)] ~?= "Mendoza",
    "un solo vuelo en la lista" ~: expectAny (ciudadMasConectada [("BsAs", "Rosario", 6.3)]) (["BsAs","Rosario"]) ,
    "hay más de una ciudad con la mayor cantidad de conexiones" ~: expectAny (ciudadMasConectada [("BsAs", "Rosario", 10.0), ("Rosario", "Córdoba", 2.0), ("Córdoba", "Salta", 3.4)])  ["Rosario", "Córdoba"],
    "la ciudad mas conectada solo aparece como origen" ~: ciudadMasConectada [("Córdoba", "Rosario", 7.8), ("Córdoba", "Neuquen", 6.5), ("Córdoba", "Salta", 7.1)] ~?= "Córdoba",
    "la ciudad mas conectada solo aparece como destino" ~: ciudadMasConectada [("Córdoba", "SantaFe", 6.2), ("Chubut", "SantaFe", 1.3), ("Misiones", "Salta", 5.8)] ~?= "SantaFe"
    ]

testsEjsePuedeLlegar :: Test
testsEjsePuedeLlegar = test [
    "caso verdadero, se puede llegar con una escala" ~: sePuedeLlegar [("BsAs", "Rosario", 1.7), ("Rosario", "Córdoba", 5.0), ("Córdoba", "BsAs", 7.1)] "BsAs" "Córdoba" ~?= True,
    "caso verdadero, se puede llegar con un unico vuelo" ~: sePuedeLlegar [("Mendoza", "Rosario", 3.2), ("Misiones", "Chubut", 8.0)] "Misiones" "Chubut" ~?= True,
    "caso verdadero, los vuelos no estan en orden" ~: sePuedeLlegar [("Misiones", "Chubut", 8.9), ("Mendoza","Misiones",5.8)] "Mendoza" "Chubut" ~?= True,
    "caso verdadero, se puede llegar con una escala y con vuelo unico" ~: sePuedeLlegar [("Mendoza", "Misiones", 5.8), ("Mendoza", "Chubut", 4.3), ("Misiones", "Chubut", 9.5)] "Mendoza" "Chubut" ~?= True,
    "caso verdadero, se puede llegar con una escala o con otra distinta" ~: sePuedeLlegar [("Mendoza", "Misiones", 3.6), ("Mendoza", "SantaCruz", 5.0), ("SantaCruz", "Chubut", 1.2), ("Misiones", "Chubut", 11.0)] "Mendoza" "Chubut" ~?= True,
    "caso falso, se puede llegar con mas de una escala" ~: sePuedeLlegar [("BsAs", "Corrientes", 7.1), ("Corrientes", "Córdoba", 1.1), ("Córdoba", "Mendoza", 8.0), ("Mendoza", "Misiones", 5.1)] "BsAs" "Misiones" ~?= False,
    "caso falso, no se puede llegar por falta de una escala" ~: sePuedeLlegar [("BsAs", "Rosario", 1.9), ("Misiones", "Salta", 7.6), ("Rosario", "RioNegro", 8.0)] "BsAs" "Salta" ~?= False,
    "caso falso, no se puede llegar con lista vacia" ~: sePuedeLlegar [] "Chubut" "Córdoba" ~?= False,
    "caso falso, origen y destino estan invertidos en el unico vuelo donde aparecen" ~: sePuedeLlegar [("BsAs", "Rosario", 5.5), ("SantaCruz", "Córdoba", 5.0), ("Corrientes", "Chubut", 8.0)] "Rosario" "BsAs" ~?= False,
    "caso falso, destino y origen no estan en la lista de vuelos" ~: sePuedeLlegar [("BsAs", "Rosario", 7.8), ("Rosario", "Córdoba", 5.4), ("Córdoba", "BsAs", 8.0)] "Chubut" "SantaFe" ~?= False
    ]

testsEjduracionDelCaminoMasRapido = test [
    "duración del camino más rápido con una escala" ~: duracionDelCaminoMasRapido [("BsAs", "Rosario", 2.7), ("Rosario", "Córdoba", 3.2), ("Córdoba", "BsAs", 8.0)] "BsAs" "Córdoba" ~?= 5.9,
    "duracion del camino mas rapido con un unico vuelo" ~: duracionDelCaminoMasRapido [("Mendoza", "Corrientes", 3.2), ("SantaCruz", "BsAs", 8.0)] "Mendoza" "Corrientes" ~?= 3.2,
    "el camino mas rapido es por una escala y existe vuelo unico" ~: duracionDelCaminoMasRapido [("Mendoza", "Corrientes", 3.2), ("SantaCruz", "Corrientes", 8.0), ("SantaCruz", "Mendoza", 2.6)] "SantaCruz" "Corrientes" ~?= 5.8,
    "el camino mas rapido es por vuelo unico y existe una escala" ~: duracionDelCaminoMasRapido [("Mendoza", "Corrientes", 7.2), ("SantaCruz", "Corrientes", 5.4), ("SantaCruz", "Mendoza", 4.6)] "SantaCruz" "Corrientes" ~?= 5.4,
    "el camino mas rapido es por mas de una escala -no permitido- pero existe vuelo unico" ~: duracionDelCaminoMasRapido [("Mendoza", "Corrientes", 3.4), ("SantaCruz", "Corrientes", 10.0), ("SantaCruz", "BsAs", 2.6), ("BsAs","Mendoza",1.2)] "SantaCruz" "Corrientes" ~?= 10,
    "la duracion del vuelo unico y por una escala es el mismo"  ~: duracionDelCaminoMasRapido [("Mendoza", "Neuquen", 3.4), ("Mendoza", "Rosario", 8.0), ("Neuquen", "Rosario", 4.6)] "Mendoza" "Rosario" ~?= 8.0,
    "existe mas de una escala y una tiene el camino mas rapido"  ~: duracionDelCaminoMasRapido [("Mendoza", "SantaCruz", 3.2), ("SantaCruz", "Corrientes", 8.0), ("Mendoza", "Chubut", 2.5), ("Chubut","Corrientes", 1.5)] "Mendoza" "Corrientes" ~?= 4.0
    ]

testsEjpuedoVolverAOrigen = test [
    "caso verdadero, puedo volver a origen con una escala" ~: puedoVolverAOrigen [("BsAs", "Rosario", 4.2), ("Rosario", "Córdoba", 5.0), ("Córdoba", "BsAs", 8.0)] "BsAs" ~?= True,
    "caso verdadero, puedo volver a origen con mas de una escala" ~: puedoVolverAOrigen [("BsAs", "Rosario", 5.5), ("Rosario", "Córdoba", 9.1), ("Córdoba", "Neuquen", 4.4), ("Neuquen", "BsAs", 8.0)] "BsAs" ~?= True,
    "caso verdadero, los vuelos estan desordenados" ~: puedoVolverAOrigen [("Neuquen", "LaRioja", 3.4),("Misiones", "Neuquen", 9.5), ("Chubut", "Misiones", 5.1), ("LaRioja", "Chubut", 7.2)] "Neuquen" ~?= True,
    "caso falso, la ciudad no esta en la lista de vuelos" ~: puedoVolverAOrigen [("Neuquen", "LaRioja", 6.2),("Misiones", "Neuquen", 8.5), ("Chubut", "Misiones", 1.4), ("LaRioja", "Chubut", 9.7)] "SantaCruz" ~?= False,
    "caso falso, falta una escala" ~: puedoVolverAOrigen [("Rosario", "SanEs", 6.2), ("SanEs", "LaPampa", 7.8), ("LaPampa", "Mendoza", 4.6), ("Corrientes", "Rosario", 5.9)] "Neuquen" ~?= False

    ]



-- Funciones extras

-- margetFloat(): Float
-- asegura: res es igual a 0.00001
margenFloat = 0.00001

-- expectAny (actual: a, expected: [a]): Test
-- asegura: res es un Test Verdadero si y sólo si actual pertenece a la lista expected
expectAny :: (Foldable t, Eq a, Show a, Show (t a)) => a -> t a -> Test
expectAny actual expected = elem actual expected ~? ("expected any of: " ++ show expected ++ "\n but got: " ++ show actual)


-- expectlistProximity (actual: [Float], expected: [Float]): Test
-- asegura: res es un Test Verdadero si y sólo si:
--                  |actual| = |expected|
--                  para todo i entero tal que 0<=i<|actual|, |actual[i] - expected[i]| < margenFloat()
expectAgenciaProximity :: AgenciaDeViajes -> AgenciaDeViajes -> Test 
expectAgenciaProximity actual expected = expectlistProximity (listaDuraciones actual) (listaDuraciones expected) 

listaDuraciones :: AgenciaDeViajes -> [Float]
listaDuraciones [] = []
listaDuraciones (x:xs) = duracion x : listaDuraciones xs

expectlistProximity:: [Float] -> [Float] -> Test
expectlistProximity actual expected = esParecidoLista actual expected ~? ("expected list: " ++ show expected ++ "\nbut got: " ++ show actual)

esParecidoLista :: [Float] -> [Float] -> Bool
esParecidoLista actual expected = (length actual) == (length expected) && (esParecidoUnaAUno actual expected)

esParecidoUnaAUno :: [Float] -> [Float] -> Bool
esParecidoUnaAUno [] [] = True
esParecidoUnaAUno (x:xs) (y:ys) = (aproximado x y) && (esParecidoUnaAUno xs ys)

aproximado :: Float -> Float -> Bool
aproximado x y = abs (x - y) < margenFloat


-- expectAnyTuplaAprox (actual: CharxFloat, expected: [CharxFloat]): Test
-- asegura: res un Test Verdadero si y sólo si:
--                  para algun i entero tal que 0<=i<|expected|,
--                         (fst expected[i]) == (fst actual) && |(snd expected[i]) - (snd actual)| < margenFloat()

expectAnyTuplaAprox :: (Char, Float) -> [(Char, Float)] -> Test
expectAnyTuplaAprox actual expected = elemAproxTupla actual expected ~? ("expected any of: " ++ show expected ++ "\nbut got: " ++ show actual)

elemAproxTupla :: (Char, Float) -> [(Char, Float)] -> Bool
elemAproxTupla _ [] = False
elemAproxTupla (ac,af) ((bc,bf):bs) = sonAprox || (elemAproxTupla (ac,af) bs)
    where sonAprox = (ac == bc) && (aproximado af bf)



-- expectPermutacion (actual: [T], expected[T]) : Test
-- asegura: res es un Test Verdadero si y sólo si:
--            para todo elemento e de tipo T, #Apariciones(actual, e) = #Apariciones(expected, e)

expectPermutacion :: (Ord a, Show a) => [a] -> [a] -> Test
expectPermutacion actual expected = esPermutacion actual expected ~? ("expected list: " ++ show expected ++ "\nbut got: " ++ show actual)

esPermutacion :: Ord a => [a] -> [a] -> Bool
esPermutacion a b = (length a == length b) && (sort a == sort b)

