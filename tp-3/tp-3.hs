{-
    Práctica de ejercicios #3 - Tipos recursivos

    1. Tipos recursivos simples

1.1. Celdas con bolitas
Representaremos una celda con bolitas de colores rojas y azules, de la siguiente manera:
-}

data Color = Azul | Rojo
    deriving (Show)

data Celda = Bolita Color Celda | CeldaVacia
    deriving (Show)

-- Implementar las siguientes funciones sobre celdas:

-- a)
nroBolitas :: Color -> Celda -> Int
--Dados un color y una celda, indica la cantidad de bolitas de ese color.
nroBolitas c CeldaVacia = 0
nroBolitas c1 (Bolita c2 ce) = unoSi(sonMismoColor c1 c2) + nroBolitas c1 ce

unoSi :: Bool -> Int
unoSi True = 1
unoSi _    = 0

sonMismoColor :: Color -> Color -> Bool
sonMismoColor Azul Azul = True
sonMismoColor Rojo Rojo = True
sonMismoColor _    _    = False

-- b)
poner :: Color -> Celda -> Celda
-- Dado un color y una celda, agrega una bolita de dicho color a la celda.
poner c CeldaVacia = Bolita c CeldaVacia
poner c1 (Bolita _ ce) = Bolita c1 ce

-- c)
sacar :: Color -> Celda -> Celda
--Dado un color y una celda, quita una bolita de dicho color de la celda.
sacar _ CeldaVacia = CeldaVacia
sacar c1 (Bolita c2 c) = if sonMismoColor c1 c2
                            then c
                            else Bolita c2 (sacar c1 c)

-- d)
ponerN :: Int -> Color -> Celda -> Celda
-- Dado un número n, un color c, y una celda, agrega n bolitas de color c a la celda.
ponerN 0 _ celda = celda
ponerN n c1 celda = Bolita c1 (ponerN (n-1) c1 celda)

{-
1.2. Camino hacia el tesoro
Tenemos los siguientes tipos de datos
-}

data Objeto = Cacharro | Tesoro
    deriving (Show)

data Camino = Fin | Cofre [Objeto] Camino | Nada Camino
    deriving (Show)

-- Denir las siguientes funciones:

-- a)
hayTesoro :: Camino -> Bool
-- Indica si hay un cofre con un tesoro en el camino.
hayTesoro Fin = False
hayTesoro (Cofre objs cam) = hayTesoroEnElCofre objs || hayTesoro cam
hayTesoro (Nada cam) = hayTesoro cam

hayTesoroEnElCofre :: [Objeto] -> Bool
hayTesoroEnElCofre  [] = False
hayTesoroEnElCofre (x:xs) = esTesoro x || hayTesoroEnElCofre xs

esTesoro :: Objeto -> Bool
esTesoro Tesoro = True
esTesoro _ = False

-- b)
pasosHastaTesoro :: Camino -> Int
-- Indica la cantidad de pasos que hay que recorrer hasta llegar al primer cofre con un tesoro.
-- Si un cofre con un tesoro está al principio del camino, la cantidad de pasos a recorrer es 0.
-- Precondición: tiene que haber al menos un tesoro.
pasosHastaTesoro (Cofre objs cam) = if hayTesoroEnElCofre objs
                                        then 0
                                        else 1 + pasosHastaTesoro cam
pasosHastaTesoro (Nada cam) = 1 + pasosHastaTesoro cam

-- c)
hayTesoroEn :: Int -> Camino -> Bool
hayTesoroEn 0 (Cofre objs _) = hayTesoroEnElCofre objs
hayTesoroEn 0 _              = False
hayTesoroEn n (Cofre _ cam)  = hayTesoroEn (n - 1) cam
hayTesoroEn n (Nada cam)     = hayTesoroEn (n - 1) cam
hayTesoroEn _ Fin            = False

-- d)
alMenosNTesoros :: Int -> Camino -> Bool
-- Indica si hay al menos n tesoros en el camino.
alMenosNTesoros n c = totalDeTesorosEnElCamino c >= n

totalDeTesorosEnElCamino :: Camino -> Int
totalDeTesorosEnElCamino Fin = 0
totalDeTesorosEnElCamino (Cofre objs cam) = totalDeTesorosEnElCofre objs + totalDeTesorosEnElCamino cam
totalDeTesorosEnElCamino (Nada cam) = totalDeTesorosEnElCamino cam

totalDeTesorosEnElCofre :: [Objeto] -> Int
totalDeTesorosEnElCofre [] = 0
totalDeTesorosEnElCofre (x:xs) = unoSi(esTesoro x) + totalDeTesorosEnElCofre xs

-- (desafío) 
cantTesorosEntre :: Int -> Int -> Camino -> Int
cantTesorosEntre _ _ Fin = 0
cantTesorosEntre 0 n2 c = contarTesorosPorNPasos (n2+1) c
cantTesorosEntre n1 n2 c = cantTesorosEntre (n1-1) (n2-1) (siguientePaso c)

contarTesorosPorNPasos :: Int -> Camino -> Int
contarTesorosPorNPasos 0 _ = 0
contarTesorosPorNPasos _ Fin = 0
contarTesorosPorNPasos n (Cofre objs cam) = totalDeTesorosEnElCofre objs + contarTesorosPorNPasos (n - 1) cam
contarTesorosPorNPasos n (Nada cam) = contarTesorosPorNPasos (n - 1) cam

siguientePaso :: Camino -> Camino
siguientePaso (Cofre _ cam) = cam
siguientePaso (Nada cam)    = cam
siguientePaso Fin           = Fin 

-- 2. Tipos arbóreos
-- 2.1. Árboles binarios
-- Dada esta denición para árboles binarios
data Tree a = EmptyT | NodeT a (Tree a) (Tree a)
    deriving (Show)
--dena las siguientes funciones utilizando recursión estructural según corresponda:
-- 1. 
sumarT :: Tree Int -> Int
-- Dado un árbol binario de enteros devuelve la suma entre sus elementos.
sumarT EmptyT = 0
sumarT (NodeT n t1 t2) = n + sumarT t1 + sumarT t2

-- 2. 
sizeT :: Tree a -> Int
--Dado un árbol binario devuelve su cantidad de elementos, es decir, el tamaño del árbol (size en inglés).
sizeT EmptyT = 0
sizeT (NodeT _ t1 t2) = 1 + sizeT t1 + sizeT t2

-- 3. 
mapDobleT :: Tree Int -> Tree Int
-- Dado un árbol de enteros devuelve un árbol con el doble de cada número.
mapDobleT EmptyT = EmptyT
mapDobleT (NodeT n t1 t2) = (NodeT (n*2) (mapDobleT t1) (mapDobleT t2))

-- 4. 
perteneceT :: Eq a => a -> Tree a -> Bool
-- Dados un elemento y un árbol binario devuelve True si existe un elemento igual a ese en el árbol.
perteneceT _ EmptyT = False
perteneceT x (NodeT i t1 t2) = (x == i) || perteneceT x t1 || perteneceT x t2


-- 5. 
aparicionesT :: Eq a => a -> Tree a -> Int
-- Dados un elemento e y un árbol binario devuelve la cantidad de elementos del árbol que son iguales a e.
aparicionesT _ EmptyT = 0
aparicionesT x (NodeT i t1 t2) = unoSi(x==i) + aparicionesT x t1 + aparicionesT x t2

-- 6.
leaves :: Tree a -> [a]
leaves (NodeT x EmptyT EmptyT) = [x]
leaves EmptyT = []
leaves (NodeT _ t1 t2) = leaves t1 ++ leaves t2
 
-- 7. 
heightT :: Tree a -> Int
-- Dado un árbol devuelve su altura.
-- La altura para EmptyT es 0, y para una hoja es 1.
heightT EmptyT = 0
heightT (NodeT _ t1 t2) = 1 + max (heightT t1) (heightT t2)

-- 8.
mirrorT :: Tree a -> Tree a
-- Dado un árbol devuelve el árbol resultante de intercambiar el hijo izquierdo con
-- el derecho, en cada nodo del árbol.
mirrorT EmptyT = EmptyT
mirrorT (NodeT n t1 t2) = NodeT n (mirrorT t2) (mirrorT t1)

-- 9. 
toList :: Tree a -> [a]
-- Dado un árbol devuelve una lista que representa el resultado de recorrerlo en modo in-order.
toList EmptyT = []
toList (NodeT x t1 t2) = toList t1 ++ [x] ++ toList t2

-- 10. 
levelN :: Int -> Tree a -> [a]
{-
Dados un número n y un árbol devuelve una lista con los nodos de nivel n. El
nivel de un nodo es la distancia que hay de la raíz hasta él. La distancia de la
raiz a sí misma es 0, y la distancia de la raiz a uno de sus hijos es 1.
Nota: El primer nivel de un árbol (su raíz) es 0.-}
levelN 0 (NodeT x _ _) = [x]
levelN n (NodeT x t1 t2) = levelN (n-1) t1 ++ levelN (n-1) t2
levelN _ EmptyT = []

-- 11. 
listPerLevel :: Tree a -> [[a]]
-- Dado un árbol devuelve una lista de listas en la que cada elemento representa un nivel de dicho árbol.
listPerLevel EmptyT = []
listPerLevel (NodeT x t1 t2) = [x] : combinarNiveles (listPerLevel t1) (listPerLevel t2)

combinarNiveles :: [[a]] -> [[a]] -> [[a]]
combinarNiveles xs [] = xs
combinarNiveles [] ys = ys
combinarNiveles (x:xs) (y:ys) = (x ++ y) : combinarNiveles xs ys

--12. 
ramaMasLarga :: Tree a -> [a]
-- Devuelve los elementos de la rama más larga del árbol
ramaMasLarga EmptyT = []
ramaMasLarga (NodeT x t1 t2) = if (heightT t1 > heightT t2)
                                    then x : ramaMasLarga t1
                                    else x : ramaMasLarga t2

-- 13. 
todosLosCaminos :: Tree a -> [[a]]
{-
Dado un árbol devuelve todos los caminos, es decir, los caminos desde la raíz
hasta cualquiera de los nodos.
ATENCIÓN: se trata de todos los caminos, y no solamente de los maximales (o
sea, de la raíz hasta la hoja), 
-}
todosLosCaminos EmptyT = []
todosLosCaminos (NodeT x t1 t2) = [x] : ( (agregarRaiz x (todosLosCaminos t1)) ++ (agregarRaiz x (todosLosCaminos t2)) )

agregarRaiz :: a -> [[a]] -> [[a]]
agregarRaiz _ [] = []
agregarRaiz x (p:ps) = (x : p) : agregarRaiz x ps

-- 2.2. Expresiones Aritméticas
-- El tipo algebraico ExpA modela expresiones aritméticas de la siguiente manera:
data ExpA = Valor Int | Sum ExpA ExpA | Prod ExpA ExpA | Neg ExpA
    deriving (Show)

-- Implementar las siguientes funciones utilizando el esquema de recursión estructural sobre Exp:
-- 1. 
eval :: ExpA -> Int
-- Dada una expresión aritmética devuelve el resultado evaluarla.
eval (Valor n) = n
eval (Sum e1 e2) = (eval e1) + (eval e2)
eval (Prod e1 e2) = (eval e1) * (eval e2)
eval (Neg n) = - (eval n)

-- 2. 
simplificar :: ExpA -> ExpA
{-
Dada una expresión aritmética, la simplica según los siguientes criterios (descritos utilizando
notación matemática convencional):
a) 0 + x = x + 0 = x
b) 0 * x = x * 0 = 0
c) 1 * x = x * 1 = x
d) - (- x) = x
-}
simplificar (Valor n) = Valor n
simplificar (Sum e1 e2) = simplSum (simplificar e1) (simplificar e2)
simplificar (Prod e1 e2) = simplProd (simplificar e1) (simplificar e2)
simplificar (Neg e1) = simplNeg (simplificar e1)

simplSum :: ExpA -> ExpA -> ExpA
simplSum (Valor 0) e2 = e2                
simplSum e1 (Valor 0) = e1                
simplSum e1 e2        = Sum e1 e2

simplProd :: ExpA -> ExpA -> ExpA
simplProd (Valor 0) _ = Valor 0           
simplProd _ (Valor 0) = Valor 0           
simplProd (Valor 1) e2 = e2               
simplProd e1 (Valor 1) = e1               
simplProd e1 e2       = Prod e1 e2

simplNeg :: ExpA -> ExpA
simplNeg (Neg e) = e                      
simplNeg e       = Neg e
