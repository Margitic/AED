module Solucion where

type Ciudad = String
type Duracion = Float
type Vuelo = (Ciudad, Ciudad, Duracion)

type AgenciaDeViajes = [Vuelo]

-- EJERCICIO 1
vuelosValidos :: AgenciaDeViajes -> Bool
vuelosValidos [] = True    
vuelosValidos (x:xs) | not (vueloValido x) || vuelosIguales x xs = False
                     | otherwise = vuelosValidos xs

vuelosIguales :: Vuelo -> AgenciaDeViajes -> Bool
vuelosIguales _ [] = False 
vuelosIguales c (x:xs) | salida c == salida x && llegada c == llegada x = True
                       | otherwise = vuelosIguales c xs 

salida :: Vuelo -> String
salida (a,b,c) = a 

llegada :: Vuelo -> String
llegada (a,b,c) = b 

tiempo :: Vuelo -> Float
tiempo (a,b,c) = c 

vueloValido :: Vuelo -> Bool
vueloValido (salida, llegada, tiempo) | salida == " " || llegada == " " || tiempo <=0 = False
                                      | otherwise = salida /= llegada && tiempo > 0


-- EJERCICIO 2
ciudadesConectadas :: AgenciaDeViajes -> Ciudad -> [Ciudad]
ciudadesConectadas [] _ = []
ciudadesConectadas (x:xs) y | y == salida x = llegada x : ciudadesConectadas xs y
                            | y == llegada x = salida x : ciudadesConectadas xs y
                            | otherwise = ciudadesConectadas xs y -- si la ciudad no esta en la lista de viajes, no se toma esa vuelo

-- EJERCICIO 3
modernizarFlota :: AgenciaDeViajes -> AgenciaDeViajes
modernizarFlota [] = []
modernizarFlota ((a,b,c):xs) = ((a,b,0.9*c)) : modernizarFlota xs


-- EJERCICIO 4
--ciudadMasConectada :: AgenciaDeViajes -> Ciudad
--ciudadMasConectada _ = "Rosario" -- Borrar y escribir el código correcto


-- EJERCICIO 5
--sePuedeLlegar :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool
--sePuedeLlegar vuelos origen destino = True -- Borrar y escribir el código correcto


-- EJERCICIO 6
--duracionDelCaminoMasRapido :: AgenciaDeViajes -> Ciudad -> Ciudad -> Duracion
--duracionDelCaminoMasRapido _ _ _ = 10.0 -- Borrar y escribir el código correcto



-- EJERCICIO 7
--puedoVolverAOrigen :: AgenciaDeViajes -> Ciudad ->  Bool
--puedoVolverAOrigen vuelos origen = True -- Borrar y escribir el código correcto