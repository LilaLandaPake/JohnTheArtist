module Artist where

import UdGraphic
import Test.QuickCheck
import Debug.Trace

-- Problema 1

separa :: Comanda -> [Comanda]
separa ( Para )= [] -- cuando la comanda tienela forma de para
separa (comanda1 :#: comanda2) =   separa(comanda1) ++ (separa (comanda2)) -- cuando la comanda rienenlaforma de  :#:
separa ( c ) = [c] -- cuando solo es una comanda simple el caso despues de para. 


-- Problema 2

ajunta :: [Comanda] -> Comanda -- construir comanda 
ajunta ([]) = Para
ajunta (x:xs) = x :#: ajunta (xs)



-- Problema 3
prop_equivalent :: Comanda -> Comanda -> Bool -- quickcheck para esto
prop_equivalent c1 c2 =  (separa c1) == (separa c2)

prop_split_join ::  Comanda -> Bool -- est esta la prop separa ajunta
prop_split_join c =  prop_equivalent (ajunta(separa(c))) c --claro porqu seapra c me deja sin el para al ajuntar 

prop_split_una :: Comanda -> Bool -- aqui digo si una commanda es valida 
prop_split_una ( Para ) = False -- cuando la comanda tienela forma de para
prop_split_una (comanda1 :#: comanda2) =   False 
prop_split_una  ( c ) =  True

prop_split_llista :: [Comanda] -> Bool -- aqui digo si una [commanda] es valida 
prop_split_llista ( [] ) = True -- 
prop_split_llista (x:xs) = (prop_split_una x) && (prop_split_llista xs ) 

prop_split :: Comanda -> Bool
prop_split c = prop_split_llista(separa(c))

-- Problema 4
copia :: Int -> Comanda -> Comanda
copia 0 c = Para
copia 1 c = c :#: (copia 0 c)
copia n c = (copia (n-1) c ) :#: c


-- Problema 5

pentagon :: Distancia -> Comanda
pentagon d = copia 5 (Avança d :#: Gira 72.0) 

-- Problema 6
poligon :: Distancia -> Int -> Angle -> Comanda
poligon d n a = copia n (Avança d :#: Gira a)

prop_poligon_pentagon :: Distancia -> Bool -- aqui pongo las ocmandas de poligon y pentagon,. 
prop_poligon_pentagon d = prop_equivalent (poligon d 5 72 ) (pentagon d)

-- Problema 7
espiral :: Distancia -> Int -> Distancia -> Angle -> Comanda
espiral d n p a  
                | d < 0 || (n <= 0 ) = Para -- no 1 porque en uno tendriamos que hacerlo una vz mas 0 esya para
                | otherwise =  Avança d :#: Gira a :#: espiral (d+p) (n-1) p a 


-- Problema 9

optimitza :: Comanda -> Comanda
optimitza = undefined

-- Problema 10

triangle :: Int -> Comanda
triangle = undefined

-- Problema 11

fulla :: Int -> Comanda
fulla = undefined

-- Problema 12

hilbert :: Int -> Comanda
hilbert = undefined

-- Problema 13

fletxa :: Int -> Comanda
fletxa = undefined

-- Problema 14

branca :: Int -> Comanda
branca = undefined
