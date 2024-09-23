
module Solucion where

type Ciudad = String
type Duracion = Float
type Vuelo = (Ciudad, Ciudad, Duracion)

type AgenciaDeViajes = [Vuelo]

-- EJERCICIO 5

sePuedeLlegarDos :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool

sePuedeLlegarDos vuelos origen destino = existeVuelo vuelos origen destino || existeEscala (listaEscalaOrigenes vuelos origen) (listaEscalaDestinos vuelos destino)

existeVuelo :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool

existeVuelo [] _ _ = False
existeVuelo [(origen,destino,duracion)] origenInput destinoInput = origen == origenInput && destino == destinoInput  

listaEscalaOrigenes :: AgenciaDeViajes -> Ciudad -> [Vuelo]
listaEscalaOrigenes [] _ = []
listaEscalaOrigenes ((origen, destino, duracion):vuelos) ciudad 

    | origen == ciudad = (origen, destino, duracion):listaEscalaOrigenes vuelos ciudad
    | origen /= ciudad = listaEscalaOrigenes vuelos ciudad

listaEscalaDestinos :: AgenciaDeViajes -> Ciudad -> [Vuelo]
listaEscalaDestinos [] _ = []
listaEscalaDestinos ((origen, destino, duracion):vuelos) ciudad 

    | destino == ciudad = (origen, destino, duracion):listaEscalaDestinos vuelos ciudad
    | destino /= ciudad = listaEscalaDestinos vuelos ciudad

existeEscala :: [Vuelo] -> [Vuelo] -> Bool 
existeEscala [] _ = False
existeEscala _ [] = False
existeEscala ((orOr, desOr, durOr):escalaOr) ((orDes, desDes, durDes):escalaDes) 
 | desOr == orDes = True
 | desOr /= orDes = existeEscala escalaOr ((orDes, desDes, durDes):escalaDes) || existeEscala ((orOr, desOr, durOr):escalaOr) escalaDes
