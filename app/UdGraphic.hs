module UdGraphic (
    Comanda(..),
    Distancia,
    Angle,
    Gramatica(..),
    gram_triangle,
    gram_hilbert,
    gram_fletxa,
    gram_fulla,
    gram_branca,
    display
    )
    where

import qualified Graphics.Rendering.OpenGL as GL
import Graphics.UI.GLUT hiding (Angle)
import Data.IORef
import Data.List
import Control.Monad( liftM, liftM2, liftM3 )
import System.Random
import Test.QuickCheck

infixr 5 :#:

-- Punts

data Pnt = Pnt Float Float
  deriving (Eq,Ord,Show)

instance Num Pnt where
  Pnt x y + Pnt x' y'  =  Pnt (x+x') (y+y')
  Pnt x y - Pnt x' y'  =  Pnt (x-x') (y-y')
  Pnt x y * Pnt x' y'  =  Pnt (x*x') (y*y')
  fromInteger          =  scalar . fromInteger
  abs (Pnt x y)        =  Pnt (abs x) (abs y)
  signum (Pnt x y)     =  Pnt (signum x) (signum y)

instance Fractional Pnt where
  Pnt x y / Pnt x' y'  =  Pnt (x/x') (y/y')
  fromRational         =  scalar . fromRational

scalar :: Float -> Pnt
scalar x  =  Pnt x x

scalarMin :: Pnt -> Pnt
scalarMin (Pnt x y)  =  scalar (x `min` y)

scalarMax :: Pnt -> Pnt
scalarMax (Pnt x y)  =  scalar (x `max` y)

dimensions :: Pnt -> (Int,Int)
dimensions (Pnt x y)  =  (ceiling x, ceiling y)

lub :: Pnt -> Pnt -> Pnt
Pnt x y `lub` Pnt x' y'  =  Pnt (x `max` x') (y `max` y')

glb :: Pnt -> Pnt -> Pnt
Pnt x y `glb` Pnt x' y'  =  Pnt (x `min` x') (y `min` y')

pointToSize :: Pnt -> Size
pointToSize (Pnt x y) = Size (ceiling x) (ceiling y)

sizeToPoint :: Size -> Pnt
sizeToPoint (Size x y) = Pnt (fromIntegral x) (fromIntegral y)

-- Colors

data Llapis = Color' GL.GLfloat GL.GLfloat GL.GLfloat
            | Transparent
            deriving (Eq, Ord, Show)

pencilToRGB :: Llapis -> GL.Color3 GL.GLfloat
pencilToRGB (Color' r g b)  =  GL.Color3 r g b
pencilToRGB Transparent  =  error "pencilToRGB: transparent"

blanc, negre, vermell, verd, blau :: Llapis
blanc   = Color' 1.0 1.0 1.0
negre   = Color' 0.0 0.0 0.0
vermell = Color' 1.0 0.0 0.0
verd    = Color' 0.0 1.0 0.0
blau    = Color' 0.0 0.0 1.0

-- Lines

data Ln = Ln Llapis Pnt Pnt
  deriving (Eq,Ord,Show)


-- Window parameters

theCanvas :: Pnt
theCanvas  =  Pnt 800 800

theBGcolor :: GL.Color3 GL.GLfloat
theBGcolor = pencilToRGB blanc



-- Main drawing and window functions

display :: Comanda -> IO ()
display c = do
  initialDisplayMode $= [DoubleBuffered]
  initialWindowSize  $= pointToSize theCanvas
  getArgsAndInitialize
  w <- createWindow "pencilcil Graphics"
  displayCallback $= draw c
  reshapeCallback $= Just (\x -> (viewport $= (Position 0 0, x)))
  --actionOnWindowClose $= ContinueExectuion
  draw c
  mainLoop

draw :: Comanda -> IO ()
draw c = do clear [ColorBuffer]
            loadIdentity
            background
            toGraphic $ rescale $ execute c
            swapBuffers

toGraphic :: [Ln] -> IO ()
toGraphic lines  = sequence_ (map f lines)
  where
  f (Ln pencil startP endP)  =
    GL.color (pencilToRGB pencil) >>
    GL.renderPrimitive GL.LineStrip (toVertex startP >> toVertex endP)

background :: IO ()
background = do GL.color theBGcolor
                GL.renderPrimitive GL.Polygon $ mapM_ GL.vertex
                      [GL.Vertex3 (-1) (-1) 0,
                       GL.Vertex3   1  (-1) 0,
                       GL.Vertex3   1    1  0,
                       GL.Vertex3 (-1)   1 (0::GL.GLfloat) ]


toVertex (Pnt x y)  =  GL.vertex $ GL.Vertex3
 (realToFrac x) (realToFrac y) (0::GL.GLfloat)



-- Definició de les comandes per moure el llapis

type Angle     = Float
type Distancia = Float
data Comanda   = Avança Distancia
               | Gira Angle
               | Comanda :#: Comanda
               | Para 
               | Branca Comanda
               deriving (Show, Eq) -- para ver lo y probar que ca bien



-- Problema 8


rad :: Angle -> Float
rad a = a * pi / 180

-- si es un avanza entonces lo que debo de hacer es, tomar la poscion actual, y 
execute :: Comanda -> [Ln]
execute c = linea
            where (_,linea) = exe_aux c (Pnt 0 0, 0, negre) -- le paso el caso base el origen a la fucnion reruciva

exe_aux :: Comanda -> (Pnt , Angle, Llapis) -> ((Pnt, Angle, Llapis), [Ln])
exe_aux (Avança d) (p, ac, l) = (( p_final , ac, l) , [Ln l p p_final] ) -- origen de la linea final final de la linea por esos son dos puntos
                                where p_final = p + Pnt (d * cos (rad ac)) (negate (d * sin (rad ac))) -- ocmo agarro solola primera coordenada del punto?
-- angulo nuevo an angulo actua ac  
exe_aux (Gira an) (p, ac, l) = ((p, ac+an,l), []) -- no dibujamos nadaaaa
exe_aux Para est_act = (est_act,[])
-- aquuiii ahora cuando hay comandas seguidas no quiero el mismo estado quier el nuevo. 
exe_aux (c1 :#: c2 ) est = (est2, lineas1 ++ lineas2)
                            where (est1, lineas1) = exe_aux c1 est   -- como agrego la nueva linea
                                  (est2, lineas2) = exe_aux c2 est1


-- el estado actualdebranca debe regreaar al princiopo
exe_aux (Branca p) est_act = (est_act, l)
                             where (_, l) = exe_aux p est_act


-- Rescales all points in a list of lines
--  from an arbitrary scale
--  to (-1.-1) - (1.1)

rescale :: [Ln] -> [Ln]
rescale lines | points == [] = []
              | otherwise    = map f lines
  where
  f (Ln pencil p q)  =  Ln pencil (g p) (g q)
  g p             =  swap ((p - p0) / s)
  points          =  [ r | Ln pencil p q <- lines, r <- [p, q] ]
  hi              =  foldr1 lub points
  lo              =  foldr1 glb points
  s               =  scalarMax (hi - lo) * scalar (0.55)
  p0              =  (hi + lo) * scalar (0.5)
  swap (Pnt x y)  =  Pnt y x



data Gramatica = Gramatica Angle String [(Char, String)]

gram_triangle :: Gramatica
gram_triangle = Gramatica 90 "+f" [('f', "f+f-f-f+f")]

gram_hilbert :: Gramatica
gram_hilbert = Gramatica 90 "l" [('l', "+rf-lfl-fr+"), ('r', "-lf+rfr+fl-")]

gram_fletxa :: Gramatica
gram_fletxa = Gramatica 60 "f" [('f', "g+f+g"), ('g', "f-g-f")]

gram_fulla :: Gramatica
gram_fulla = Gramatica 45 "f" [('f', "g[-f][+f][gf]"), ('g', "gg")]

gram_branca :: Gramatica
gram_branca = Gramatica 22.5 "g" [('g', "f-[[g]+g]+f[+fg]-g"), ('f', "ff")]

-- Generators for QuickCheck

instance Arbitrary Llapis where
    arbitrary  =  sized pencil
        where
          pencil n  =  elements [negre,vermell,verd,blau,blanc,Transparent]


instance Arbitrary Comanda where
    arbitrary  =  sized cmd
        where
          cmd n  |  n <= 0     =  oneof [liftM (Avança . abs) arbitrary,
                                         liftM Gira arbitrary,
                                         return Para]
                 |  otherwise  =  liftM2 (:#:) (cmd (n `div` 2)) (cmd (n `div`2))

