module Solucion where

type Ciudad = String
type Duracion = Float
type Vuelo = (Ciudad, Ciudad, Duracion)

type AgenciaDeViajes = [Vuelo]

-- EJERCICIO 1
vuelosValidos :: AgenciaDeViajes -> Bool
vuelosValidos [] = True
vuelosValidos (v:vs) | not (vueloValido v) || vueloRepetido v vs= False
                     | otherwise = vuelosValidos vs
                     where vueloValido (a,b,c) = a /= b && c > 0

vueloRepetido :: Vuelo -> AgenciaDeViajes -> Bool
vueloRepetido _ [] = False
vueloRepetido a (v:vs) | partida a == partida v && destino a == destino v = True
                       | otherwise = vueloRepetido a vs
                       where partida (a,b,c) = a
                             destino (a,b,c) = b

-- EJERCICIO 2
ciudadesConectadas :: AgenciaDeViajes -> Ciudad -> [Ciudad]
ciudadesConectadas [] _ = []
ciudadesConectadas (v:vs) c | c == partida v = destino v : ciudadesConectadas vs c
                            | c == destino v = partida v : ciudadesConectadas vs c
                            | otherwise = ciudadesConectadas vs c
                            where partida (a,b,c) = a
                                  destino (a,b,c) = b

-- EJERCICIO 3
modernizarFlota :: AgenciaDeViajes -> AgenciaDeViajes
modernizarFlota [] = []
modernizarFlota ((a,b,c):vs) = ((a,b, c * 0.9)) : modernizarFlota vs


-- EJERCICIO 4
ciudadMasConectada :: AgenciaDeViajes -> Ciudad
ciudadMasConectada [] = []


-- EJERCICIO 5
sePuedeLlegar :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool
sePuedeLlegar vuelos origen destino = True -- Borrar y escribir el código correcto


-- EJERCICIO 6
duracionDelCaminoMasRapido :: AgenciaDeViajes -> Ciudad -> Ciudad -> Duracion
duracionDelCaminoMasRapido _ _ _ = 10.0 -- Borrar y escribir el código correcto



-- EJERCICIO 7
puedoVolverAOrigen :: AgenciaDeViajes -> Ciudad ->  Bool
puedoVolverAOrigen vuelos origen = True -- Borrar y escribir el código correcto