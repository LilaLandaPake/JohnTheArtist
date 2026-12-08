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
ajunta([x]) = x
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
optimitza c = ajunta(re_canvia(separa c))

re_canvia :: [Comanda] -> [Comanda]

re_canvia l 
        | (l == l2) = l 
        | otherwise = re_canvia l2
        where l2 = opt_aux l 
-- porque si no son iguales significa que debemos hacerle otra pasada porque se pnos pudo escapar un gira 0 despues de una modificacion

opt_aux :: [Comanda] -> [Comanda]
opt_aux [] = []
opt_aux (Gira 0 : xs) = opt_aux(xs)
opt_aux (Avança 0 : xs )= opt_aux(xs)
opt_aux (Avança d1 :Avança d2 : xs) = opt_aux (Avança (d1+d2) : xs ) 
opt_aux (Gira a1 : Gira a2 : xs) = opt_aux (Gira (a1+a2) : xs )
opt_aux (x:xs) = x : opt_aux xs



-- Problema 10

triangle :: Int -> Comanda
triangle n = dibuixa gram_triangle n 

-- que comadna veuelve 
dibuixa :: Gramatica -> Int -> Comanda
dibuixa g n = traduce g (expande g n)

expande :: Gramatica -> Int -> String
-- uno de los param es de tipo gramatica
expande (Gramatica _ val_ini _) 0 = val_ini
expande g n = paso g (expande g (n-1))



paso :: Gramatica -> String -> String
paso (Gramatica _ _ reglas) texto = paso_aux reglas texto

paso_aux :: [(Char, String)] -> String -> String
paso_aux _ [] = []
paso_aux regles (x:xs) =  (busca x regles) ++ (paso_aux regles xs) -- AQUI ES DONDE RECURSIVAMENTE LLAMAMOS A EL CAMBIO DE TOSOS LOS CARACTERES


--cambia el caracter porla regla de la gramatica pasamos [char string son reglas predefinidas de por ejempo f-> pasa a ser +f blah blah blah]
busca :: Char -> [(Char, String)]-> String
busca c1 [] = [c1] -- no hay reglas de caratter se queda ifgual
busca c1 ( (c2 , s) :xs ) 
                        | c1 == c2 = s  -- SOLO DEVOLVEMOS ESE UNICO CARACTER
                        | otherwise = busca c1 xs



-- depentiendo de la gramatica que tengo convertirlo en su comadna correspondiente
--òrque caa gramatica tienenun angulo diferente parametrizarlo
traduce :: Gramatica -> String -> Comanda
traduce (Gramatica ang _ _) s = trad_recur ang s

-- dada una lista de srtings traducirlos a comandas
trad_recur :: Angle -> String -> Comanda
trad_recur _ [] = Para

-- ahoraita solo triangulo 
trad_recur a ('f' : xs) = Avança 10 :#: trad_recur a xs
trad_recur a ( '+' : xs ) = Gira (-a) :#: trad_recur a xs -- antihorrio
trad_recur a ( '-' : xs ) = Gira a :#: trad_recur a xs
trad_recur a ('g' : xs) = Avança 10 :#: trad_recur a xs

-- otra gramatica

-- como tratar los diferentes simbolos de fulla
trad_recur a ('[' : xs ) = Branca (trad_recur a dentro) :#: trad_recur a fuera
                           where (dentro, fuera) = particiones xs

trad_recur a ( _ : xs ) = trad_recur a xs


particiones :: String -> (String, String)
particiones t = parte_aux 0 t     


-- el problema es que es lo qye hay detro. 
parte_aux :: Int -> String -> (String, String)
parte_aux _ []         = ([], [])
parte_aux 0 (']' : xs) = ([], xs)

--n-1 un nuvel dentro de donde esto
parte_aux n (']' : xs) = (']': dentro, fuera)
                        where (dentro, fuera) = parte_aux (n-1) xs
--un nuevo nivel que se abre
parte_aux n ('[' : xs) = ('[': dentro , fuera)
                         where (dentro ,fuera) = parte_aux (n+1) xs

parte_aux n (x : xs)   = ((x:dentro), fuera)
                         where (dentro, fuera) = parte_aux n xs 


-- Problema 11

fulla :: Int -> Comanda
fulla n = dibuixa gram_fulla n 

-- Problema 12

hilbert :: Int -> Comanda
hilbert n = dibuixa gram_hilbert n 

-- Problema 13

fletxa :: Int -> Comanda
fletxa n = dibuixa gram_fletxa n 

-- Problema 14

branca :: Int -> Comanda
branca n = dibuixa gram_branca n 
