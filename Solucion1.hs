 {-- Nombre de grupo: "Programando_Haskell
     Integrante1: Freitas Alejandro, alejandrofreitas@gmail.com, 95922287
     Integrante2: Turri Antonio, turriantonio1@gmail.com, 45871038
     Integrante3: Margitic Francisco, margitic.fran@gmail.com, 42314017 --}

module Solucion where

type Ciudad = String
type Duracion = Float
type Vuelo = (Ciudad, Ciudad, Duracion)
type AgenciaDeViajes = [Vuelo]

--Funciones Auxiliares utilizadas en varios ejercicios

partida :: Vuelo -> Ciudad
partida (a,b,c) = a

destino :: Vuelo -> Ciudad
destino (a,b,c) = b

duracion :: Vuelo -> Duracion
duracion (a,b,c) = c

listaVuelosXCiudadPartida :: AgenciaDeViajes -> Ciudad -> AgenciaDeViajes
listaVuelosXCiudadPartida [] _ = []
listaVuelosXCiudadPartida (v:vs) c | c == partida v = v : listaVuelosXCiudadPartida vs c
                                   | otherwise = listaVuelosXCiudadPartida vs c
{-- dada una lista de vuelos y una ciudad nos devuelve la lista donde 
dicha ciudad es partida de todos los vuelos --}

listaVuelosXCiudadDestino :: AgenciaDeViajes -> Ciudad -> AgenciaDeViajes 
listaVuelosXCiudadDestino [] _ = []
listaVuelosXCiudadDestino (v:vs) c | c == destino v = v : listaVuelosXCiudadDestino vs c
                                   | otherwise = listaVuelosXCiudadDestino vs c
{-- dada una lista de vuelos y una ciudad nos devuelve la lista donde 
dicha ciudad es destino de todos los vuelos --}

existeVuelo :: (Ciudad,Ciudad) -> AgenciaDeViajes -> Bool
existeVuelo _ [] = False
existeVuelo (p,d) (v:vs) | p == partida v && d == destino v = True
                         | otherwise = existeVuelo (p,d) vs
{-- dada una dupla de Ciudades nos dice si existe algun vuelo
en la lista tal que partida == ciudad1 y destino == ciudad2 --}

vuelo :: (Ciudad,Ciudad) -> AgenciaDeViajes -> Vuelo
vuelo (p,d) (v:vs) | p == partida v && d == destino v = v 
                   | otherwise = vuelo (p,d) vs

existeEscala :: AgenciaDeViajes -> AgenciaDeViajes -> Bool
existeEscala [] _ = False
existeEscala _ [] = False
existeEscala (v:vs) (b:bs) | existeEscalaAux (v:vs) (b:bs) =  True
                           | otherwise = existeEscala vs (b:bs)

existeEscalaAux :: AgenciaDeViajes -> AgenciaDeViajes -> Bool
existeEscalaAux _ [] = False
existeEscalaAux (v:vs) (b:bs) | destino v == partida b = True
                              | otherwise = existeEscalaAux (v:vs) bs
{-- dadas dos listas nos dice si existe algun vuelo tal que
exista alguna ciudad que sea destino en la primer lista y 
partida en la segunda, especialmente útil cuando es usada con
las funciones listaVuelosXCiudadPartida y listaVuelosXCiudadDestino --}

-- EJERCICIO 1

vuelosValidos :: AgenciaDeViajes -> Bool
vuelosValidos [] = True
vuelosValidos (v:vs) | not (vueloValido v) || vueloRepetido v vs= False
                     | otherwise = vuelosValidos vs
                     where vueloValido (a,b,c) = a /= b && c > 0 && a /= " " && b /= " "
                           vueloRepetido a [] = False
                           vueloRepetido a (v:vs) | partida a == partida v && destino a == destino v = True
                                                  | otherwise = vueloRepetido a vs

-- EJERCICIO 2

ciudadesConectadas :: AgenciaDeViajes -> Ciudad -> [Ciudad]
ciudadesConectadas [] _ = []
ciudadesConectadas (v:vs) c | c == partida v = destino v : ciudadesConectadas vs c
                            | c == destino v = partida v : ciudadesConectadas vs c
                            | otherwise = ciudadesConectadas vs c

-- EJERCICIO 3

modernizarFlota :: AgenciaDeViajes -> AgenciaDeViajes
modernizarFlota [] = []
modernizarFlota ((a,b,c):vs) = (a,b, c * 0.9) : modernizarFlota vs

-- EJERCICIO 4

ciudadMasConectada :: AgenciaDeViajes -> Ciudad
ciudadMasConectada (v:vs) = ciudadMasConectadaAux (limpiaSecuenciaTuplas(ciudadesYSuCantidadDeConexiones (v:vs) (v:vs)))

ciudadMasConectadaAux :: [(Ciudad,Integer)] -> Ciudad
ciudadMasConectadaAux [] = []
ciudadMasConectadaAux [c] = fst c
ciudadMasConectadaAux (c:d:cs) | snd c >= snd d = ciudadMasConectadaAux (c:cs)
                               | otherwise = ciudadMasConectadaAux (d:cs)
{-- como la signatura de la función nos pide listas de vuelos y nosotros tenemos 
lista de (ciudad,integer), creamos esta función auxiliar que reciba nuestra tupla --}

ciudadesYSuCantidadDeConexiones :: AgenciaDeViajes -> AgenciaDeViajes -> [(Ciudad, Integer)]
ciudadesYSuCantidadDeConexiones [] _ = []
ciudadesYSuCantidadDeConexiones [v] [c] = [(partida v, 1),(destino v, 1)]
ciudadesYSuCantidadDeConexiones (v:vs) (c:d:cs) = 
    (partida v, cantidadConexionesPartida) : (destino v, cantidadConexionesDestino ) : ciudadesYSuCantidadDeConexiones vs (c:d:cs)
    where cantidadConexionesPartida = cantidadDeConexiones (listaVuelosXCiudadPartida (c:d:cs) (partida v) ++ listaVuelosXCiudadDestino (c:d:cs) (partida v))
          cantidadConexionesDestino = cantidadDeConexiones (listaVuelosXCiudadPartida (c:d:cs) (destino v) ++ listaVuelosXCiudadDestino (c:d:cs) (destino v))
{-- para no perder información creamos una función donde se recibe la misma lista dos veces y
devuelve la lista de tuplas (ciudad, su cantidad de conexiones). para contar todas sus conexiones
concatenamos la lista que incluye todos los vuelos donde la ciudad es "partida" con la lista donde
es "destino" --}

cantidadDeConexiones :: AgenciaDeViajes -> Integer
cantidadDeConexiones [] = 0
cantidadDeConexiones [c] = 1
cantidadDeConexiones (c:cs) = 1 + cantidadDeConexiones cs

limpiaSecuenciaTuplas :: [(Ciudad, Integer)] -> [(Ciudad, Integer)]
limpiaSecuenciaTuplas [] = []
limpiaSecuenciaTuplas (c:cs) | fst c `pertenece` cs = limpiaSecuenciaTuplas cs
                             | otherwise = c : limpiaSecuenciaTuplas cs
                             where pertenece _ [] = False
                                   pertenece d (c:cs) | d == fst c = True
                                                      | otherwise = pertenece d cs
{-- elimina tuplas repetidas creadas por la función ciudadesYSuCantidadDeConexiones --}

-- EJERCICIO 5

sePuedeLlegar :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool
sePuedeLlegar [] _ _ = False
sePuedeLlegar (v:vs) p d = existeVuelo (p,d) (v:vs) || existeEscala (listaVuelosXCiudadPartida (v:vs) p) (listaVuelosXCiudadDestino (v:vs) d)
                         
-- EJERCICIO 6

duracionDelCaminoMasRapido :: AgenciaDeViajes -> Ciudad -> Ciudad -> Duracion
duracionDelCaminoMasRapido (v:vs) p d
                         | existeVuelo (p,d) (v:vs) && not hayEscala = directo 
                         | not (existeVuelo (p,d) (v:vs)) && hayEscala = escala 
                         | otherwise = menorTiempo directo escala
                         where escala = escalaMasRapida (todosSusVuelos (listaVuelosXCiudadPartida (v:vs) p) (listaVuelosXCiudadDestino (v:vs) d))
                               directo = duracion (vuelo (p,d) (v:vs))
                               hayEscala = existeEscala (listaVuelosXCiudadPartida (v:vs) p) (listaVuelosXCiudadDestino (v:vs) d)
                               menorTiempo n m | n <= m = n
                                               | otherwise = m
{-- si solo existe vuelo directo, devuelve la duración de este. si solo
existen vuelos con escalas, devuelve la duración de la escala más rápida.
en caso de que existan ambas opciones, devuelve la de menor duración --}

todosSusVuelos :: AgenciaDeViajes -> AgenciaDeViajes -> [(Vuelo,Vuelo)]
todosSusVuelos [] _ = []
todosSusVuelos _ [] = []
todosSusVuelos (v:vs) (b:bs) = todosSusVuelosAux (v:vs) (b:bs) ++ todosSusVuelos vs (b:bs)

todosSusVuelosAux :: AgenciaDeViajes -> AgenciaDeViajes -> [(Vuelo,Vuelo)]
todosSusVuelosAux _ [] = []
todosSusVuelosAux (v:vs) (b:bs) | destino v == partida b = (v,b) : todosSusVuelosAux (v:vs) bs
                                | otherwise = todosSusVuelosAux (v:vs) bs
{-- como por el requiere los vuelos pueden tener como mucho una escala, creamos esta
funcion que devuelve la dupla de vuelos con escala --}

escalaMasRapida :: [(Vuelo,Vuelo)] -> Duracion
escalaMasRapida [(v,b)] = duracion v + duracion b  
escalaMasRapida (v:b:vs) | duracionTotal v <= duracionTotal b = escalaMasRapida (v:vs)
                         | otherwise = escalaMasRapida (b:vs)     
                         where duracionTotal (v,b) = duracion v + duracion b                                       
{-- tomando la lista de duplas de vuelos con escala, busca la de menor
duracion total --}

-- EJERCICIO 7

puedoVolverAOrigen :: AgenciaDeViajes -> Ciudad ->  Bool
puedoVolverAOrigen (v:vs) c = puedoVolverAOrigenAux (listaVuelosXCiudadPartida (v:vs) c) (v:vs) c
{-- al usar listaVuelosXCiudadPartida, se aproxima a la segunda lista
con una en la cual todos los vuelos parten desde la ciudad que nos interesa --}

puedoVolverAOrigenAux :: AgenciaDeViajes -> AgenciaDeViajes -> Ciudad -> Bool
puedoVolverAOrigenAux [] _ _ = False
puedoVolverAOrigenAux _ [] _ = False
puedoVolverAOrigenAux (v:vs) (c:cs) d | existeEscala (v:vs) (listaVuelosXCiudadDestino (c:cs) d) = True
                                      | otherwise = puedoVolverAOrigenAux (listaEscalas (c:cs) (v:vs)) (c:cs) d 
{-- funcion auxiliar que nos permite ingresar la lista de vuelos dos veces,
deja fija una lista pasandola por la funcion listaVuelosXCiudadDestino e intenta
aproximarse desde la partida. la función buscara si alguno de los destinos de
la primer lista posee escala con alguno de la segunda lista, en caso contrario,
creara una lista de todos los vuelos donde el destino anterior ahora sea la 
partida y buscara nuevamente si existe alguna escala, esto se repetira hasta
hallar alguna o llegar a una lista de vuelos vacia --}

listaEscalas :: AgenciaDeViajes -> AgenciaDeViajes -> AgenciaDeViajes
listaEscalas _ [] = []
listaEscalas (v:vs) [(a,b,c)] = listaEscalasAux (v:vs) a 
listaEscalas (v:vs) ((a,b,c):cs) = listaEscalasAux (v:vs) a ++ listaEscalas (v:vs) cs

listaEscalasAux :: AgenciaDeViajes -> Ciudad -> AgenciaDeViajes 
listaEscalasAux [] _ = []
listaEscalasAux (v:vs) c | destino v == c = v : listaEscalasAux vs c
                         | otherwise = listaEscalasAux vs c
{-- dadas dos listas de vuelos listaEscalas, devuelve una lista con todos los vuelos que 
poseen una unica escala --}