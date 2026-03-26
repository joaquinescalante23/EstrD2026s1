-- Práctica de ejercicios # 2 - Listas y Recursión

-- 1. Recursión sobre listas
-- Defina las siguientes funciones utilizando recursión estructural sobre listas, salvo que se indique lo contrario:

-- 1. Dada una lista de enteros devuelve la suma de todos sus elementos. 
sumatoria :: [Int] -> Int
sumatoria [] 	 =	0
sumatoria (x:xs) = x + sumatoria xs


-- 2. Dada una lista de elementos de algún tipo devuelve el largo de esa lista, es decir, la cantidad de elementos que posee. 
longitud :: [a] -> Int
longitud [] 	= 0
longitud (x:xs) = 1 + longitud xs

-- 3. Dada una lista de enteros, devuelve la lista de los sucesores de cada entero.
sucesores :: [Int] -> [Int]
sucesores [] 	 = []
sucesores (x:xs) = (x+1) : sucesores xs


-- 4. Dada una lista de booleanos devuelve True si todos sus elementos son True.
conjuncion :: [Bool] -> Bool
conjuncion [] 	  = True
conjuncion (x:xs) = x && conjuncion xs

-- 5. Dada una lista de booleanos devuelve True si alguno de sus elementos es True. 
disyuncion :: [Bool] -> Bool
disyuncion [] 	  = True
disyuncion (x:xs) = x || disyuncion xs

-- 6. Dada una lista de listas, devuelve una única lista con todos sus elementos.
aplanar :: [[a]] -> [a]
aplanar [] 	   = []
aplanar (x:xs) = x ++ aplanar xs

-- 7. Dados un elemento e y una lista xs devuelve True si existe un elemento en xs que sea igual a e.
pertenece :: Eq a => a -> [a] -> Bool
pertenece _ [] 	   = False
pertenece y (x:xs) = y==x || pertenece y xs

-- 8. Dados un elemento e y una lista xs cuenta la cantidad de apariciones de e en xs. 
apariciones :: Eq a => a -> [a] -> Int
apariciones _ []	 = 0
apariciones y (x:xs) = unoSi (y==x) + apariciones y xs

unoSi :: Bool -> Int
unoSi True = 1
unoSi _	   = 0

-- 9. Dados un número n y una lista xs, devuelve todos los elementos de xs que son menores a n.
losMenoresA :: Int -> [Int] -> [Int]
losMenoresA _ []     = []
losMenoresA y (x:xs) = if (y>x) 
					   		then x : losMenoresA y xs
					   		else losMenoresA y xs

-- 10. Dados un número n y una lista de listas, devuelve la lista de aquellas listas que tienen más de n elementos.
lasDeLongitudMayorA :: Int -> [[a]] -> [[a]]
lasDeLongitudMayorA _ []     = []
lasDeLongitudMayorA y (x:xs) = if longitud x > y
									then x : lasDeLongitudMayorA y xs
									else lasDeLongitudMayorA y xs

-- 11. Dados una lista y un elemento, devuelve una lista con ese elemento agregado al final de la lista.
agregarAlFinal :: [a] -> a -> [a]
agregarAlFinal []     y = (y:[])
agregarAlFinal (x:xs) y = x : agregarAlFinal xs y

-- 12. Dadas dos listas devuelve la lista con todos los elementos de la primera lista y todos los 
-- elementos de la segunda a continuación. Definida en Haskell como (++).
agregar :: [a] -> [a] -> [a]
agregar [] 	   y  = y
agregar x     []  = x
agregar (x:xs) y  = x : agregar xs y

-- 13. Dada una lista devuelve la lista con los mismos elementos de atrás para adelante. Definida en Haskell como reverse. 
reversa :: [a] -> [a]
reversa [] 	   = []
reversa (x:xs) = (reversa xs) ++ [x]

{-14. Dadas dos listas de enteros, devuelve una lista donde el elemento en la posición n es el
máximo entre el elemento n de la primera lista y de la segunda lista, teniendo en cuenta que
las listas no necesariamente tienen la misma longitud. -}
zipMaximos :: [Int] -> [Int] -> [Int]
zipMaximos x 	   []    = x
zipMaximos [] 	   y     = y
zipMaximos (x:xs) (y:ys) = maxEntre x y : zipMaximos xs ys

maxEntre :: Int -> Int -> Int
maxEntre x y = if x >= y 
					then x
					else y

-- 15. Dada una lista devuelve el mínimo
elMinimo :: Ord a => [a] -> a
elMinimo (x:[])   = x
elMinimo (x:y:xs) = elMinimo ((minEntre x y):xs)

minEntre :: Ord a => a -> a -> a
minEntre x y = if x <= y
 					then x
 					else y

