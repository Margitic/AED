
module Solucion where

type Ciudad = String
type Duracion = Float
type Vuelo = (Ciudad, Ciudad, Duracion)

type AgenciaDeViajes = [Vuelo]

-- EJERCICIO 5

sePuedeLlegarDos :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool

sePuedeLlegarDos vuelos origen destino = existeVuelo vuelos origen destino || existeEscala (listaOrigenes vuelos origen) (listaDestinos vuelos destino)

existeVuelo :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool

existeVuelo [] _ _ = False
existeVuelo ((origen,destino,duracion):vuelos) origenInput destinoInput
  | origen == origenInput && destino == destinoInput = True
  | origen /= origenInput || destino /= destinoInput = existeVuelo vuelos origenInput destinoInput
  | otherwise = False

                                                                      

listaOrigenes :: AgenciaDeViajes -> Ciudad -> [Vuelo]
listaOrigenes [] _ = []
listaOrigenes ((origen, destino, duracion):vuelos) ciudad 
  | origen == ciudad = (origen, destino, duracion):listaOrigenes vuelos ciudad
  | origen /= ciudad = listaOrigenes vuelos ciudad

listaDestinos :: AgenciaDeViajes -> Ciudad -> [Vuelo]
listaDestinos [] _ = []
listaDestinos ((origen, destino, duracion):vuelos) ciudad 
  | destino == ciudad = (origen, destino, duracion):listaDestinos vuelos ciudad
  | destino /= ciudad = listaDestinos vuelos ciudad

existeEscala :: [Vuelo] -> [Vuelo] -> Bool 
existeEscala [] _ = False
existeEscala _ [] = False
existeEscala ((orOr, desOr, durOr):escalaOr) ((orDes, desDes, durDes):escalaDes) 
  | desOr == orDes = True
  | desOr /= orDes = existeEscala escalaOr ((orDes, desDes, durDes):escalaDes) || existeEscala ((orOr, desOr, durOr):escalaOr) escalaDes

-- Ejercicio 6


duracionDelCaminoMasRapido :: AgenciaDeViajes -> Ciudad -> Ciudad -> Duracion 

duracionDelCaminoMasRapido vuelos origen destino

  | escalaMasRapida (listaDeEscalas (listaOrigenes vuelos origen) (listaDestinos vuelos destino)) > duracionVueloDirecto vuelos origen destino && duracionVueloDirecto vuelos origen destino > 0 = duracionVueloDirecto vuelos origen destino
  | escalaMasRapida (listaDeEscalas (listaOrigenes vuelos origen) (listaDestinos vuelos destino)) == 0 && duracionVueloDirecto vuelos origen destino > 0 = duracionVueloDirecto vuelos origen destino
  | escalaMasRapida (listaDeEscalas (listaOrigenes vuelos origen) (listaDestinos vuelos destino)) > 0 = escalaMasRapida (listaDeEscalas (listaOrigenes vuelos origen) (listaDestinos vuelos destino))


listaDeEscalas :: [Vuelo] -> [Vuelo] -> [Duracion]

listaDeEscalas [] _ = []
listaDeEscalas _ [] = []
listaDeEscalas ((orOr, desOr, durOr):escalaOr) ((orDes, desDes, durDes):escalaDes) 
  | desOr == orDes = (durOr + durDes):listaDeEscalas escalaOr escalaDes
  | desOr /= orDes = listaDeEscalas escalaOr ((orDes, desDes, durDes):escalaDes) ++ listaDeEscalas ((orOr, desOr, durOr):escalaOr) escalaDes 

escalaMasRapida :: [Duracion] -> Duracion

escalaMasRapida [] = 0
escalaMasRapida [duracion] = duracion 
escalaMasRapida (duracionx:duraciony:duracions) 
  | duracionx <= duraciony = escalaMasRapida (duracionx:duracions)
  | otherwise = escalaMasRapida (duraciony:duracions) 

duracionVueloDirecto :: AgenciaDeViajes -> Ciudad -> Ciudad -> Duracion

duracionVueloDirecto [] _ _ = 0
duracionVueloDirecto ((origen,destino,duracion):vuelos) origenInput destinoInput 
  | origen == origenInput && destino == destinoInput = duracion
  | origen /= origenInput || destino /= destinoInput = duracionVueloDirecto vuelos origenInput destinoInput
  | otherwise = 0
