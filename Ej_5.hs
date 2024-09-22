
module Solucion where

type Ciudad = String
type Duracion = Float
type Vuelo = (Ciudad, Ciudad, Duracion)

type AgenciaDeViajes = [Vuelo]

-- EJERCICIO 5

sePuedeLlegar :: AgenciaDeViajes -> Ciudad -> Ciudad -> Bool
sePuedeLlegar [] _ _ = False
sePuedeLlegar [(or,des,dur)] orIn desIn = or == orIn && des == desIn  

sePuedeLlegar ((or, des, a):(orEsc, desEsc, b):vs) orIn desIn
 | (or, des) == (orIn, desIn) = True 
 | or /= orIn && des /= desIn = sePuedeLlegar ((orEsc, desEsc, b):vs) orIn desIn
 | or == orIn && des /= desIn && desEsc == desIn && (orEsc == des || orEsc == orIn) = True
 | or /= orIn && des == desIn && orEsc == orIn && (desEsc == or || desEsc == desIn) = True
 | or == orIn && des /= desIn && desEsc /= desIn && orEsc == des = sePuedeLlegar ((or,des, a):vs) orIn desIn
 | or /= orIn && des == desIn && orEsc /= orIn && desEsc == or = sePuedeLlegar ((or,des, a):vs) orIn desIn
 | otherwise = False 

 