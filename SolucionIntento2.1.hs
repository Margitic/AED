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
                     where vueloValido (a,b,c) = a /= b && c > 0 && a /= " " && b /= " "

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
ciudadMasConectada (v:vs) = ciudadMasConectadaAux (limpiaSecuenciaTuplas(ciudadesYSuCantidadDeConexiones (v:vs) (v:vs)))

ciudadMasConectadaAux :: [(Ciudad,Integer)] -> Ciudad
ciudadMasConectadaAux [] = []
ciudadMasConectadaAux (c:[]) = fst c
ciudadMasConectadaAux (c:d:cs) | snd c >= snd d = ciudadMasConectadaAux (c:cs)
                               | otherwise = ciudadMasConectadaAux (d:cs)

ciudadesYSuCantidadDeConexiones :: AgenciaDeViajes -> AgenciaDeViajes -> [(Ciudad, Integer)]
ciudadesYSuCantidadDeConexiones [] _ = []
ciudadesYSuCantidadDeConexiones (v:vs) (c:d:cs) = (partida v, cantidadDeConexiones (listaVuelosXCiudadPartida (c:d:cs) (partida v) ++ listaVuelosXCiudadDestino (c:d:cs) (partida v))) :
                                                  (destino v, cantidadDeConexiones (listaVuelosXCiudadPartida (c:d:cs) (destino v) ++ listaVuelosXCiudadDestino (c:d:cs) (destino v))) :
                                                  ciudadesYSuCantidadDeConexiones vs (c:d:cs)
                                                  where partida (a,b,c) = a
                                                        destino (a,b,c) = b
limpiaSecuenciaTuplas :: [(Ciudad, Integer)] -> [(Ciudad, Integer)]
limpiaSecuenciaTuplas [] = []
limpiaSecuenciaTuplas (c:cs) | fst c `pertenece` cs = limpiaSecuenciaTuplas cs
                             | otherwise = c : limpiaSecuenciaTuplas cs
                             
pertenece :: Ciudad -> [(Ciudad, Integer)] -> Bool
pertenece _ [] = False
pertenece d (c:cs) | d == fst c = True 
                   | otherwise = pertenece d cs
cantidadDeConexiones :: AgenciaDeViajes -> Integer
cantidadDeConexiones [] = 0
cantidadDeConexiones [c] = 1
cantidadDeConexiones (c:cs) = 1 + cantidadDeConexiones cs

-- EJERCICIO 5
sePuedeLlegar :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool
sePuedeLlegar [] _ _ = False
sePuedeLlegar (v:vs) p d = existeVuelo (p,d) (v:vs) || existeEscala (listaVuelosXCiudadPartida (v:vs) p) (listaVuelosXCiudadDestino (v:vs) d)
                         

existeVuelo :: (Ciudad,Ciudad) -> AgenciaDeViajes -> Bool
existeVuelo _ [] = False
existeVuelo (p,d) (v:vs) | p == partida v && d == destino v = True
                         | otherwise = existeVuelo (p,d) vs
                         where partida (a,b,c) = a 
                               destino (a,b,c) = b

existeEscala :: AgenciaDeViajes -> AgenciaDeViajes -> Bool
existeEscala [] _ = False
existeEscala (v:vs) (b:bs) | existeEscalaAux (v:vs) (b:bs) =  True
                           | otherwise = existeEscala vs (b:bs)

existeEscalaAux :: AgenciaDeViajes -> AgenciaDeViajes -> Bool
existeEscalaAux _ [] = False
existeEscalaAux (v:vs) (b:bs) | destino v == partida b = True
                              | otherwise = existeEscalaAux (v:vs) bs
                              where partida (a,b,c) = a 
                                    destino (a,b,c) = b


listaVuelosXCiudadPartida :: AgenciaDeViajes -> Ciudad -> AgenciaDeViajes
listaVuelosXCiudadPartida [] _ = []
listaVuelosXCiudadPartida (v:vs) c | c == partida v = v : listaVuelosXCiudadPartida vs c
                                   | otherwise = listaVuelosXCiudadPartida vs c
                                   where partida (a,b,c) = a

listaVuelosXCiudadDestino :: AgenciaDeViajes -> Ciudad -> AgenciaDeViajes 
listaVuelosXCiudadDestino [] _ = []
listaVuelosXCiudadDestino (v:vs) c | c == destino v = v : listaVuelosXCiudadDestino vs c
                                   | otherwise = listaVuelosXCiudadDestino vs c
                                   where destino (a,b,c) = b


-- EJERCICIO 6
duracionDelCaminoMasRapido :: AgenciaDeViajes -> Ciudad -> Ciudad -> Duracion
duracionDelCaminoMasRapido _ _ _ = 10.0 -- Borrar y escribir el código correcto



-- EJERCICIO 7
puedoVolverAOrigen :: AgenciaDeViajes -> Ciudad ->  Bool
puedoVolverAOrigen vuelos origen = True -- Borrar y escribir el código correcto
