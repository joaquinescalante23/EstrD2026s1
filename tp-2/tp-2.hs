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


{-
2. Recursión sobre números
Dena las siguientes funciones utilizando recursión sobre números enteros, salvo que se indique
lo contrario:
-}

-- 1. Dado un número n se devuelve la multiplicación de este número y todos sus anteriores hasta 
-- llegar a 0. Si n es 0 devuelve 1. La función es parcial si n es negativo.
factorial :: Int -> Int
-- PREC: n no puede ser negativo.
factorial 0 = 1
factorial n = n * factorial (n-1)

-- 2. Dado un número n devuelve una lista cuyos elementos sean los números comprendidos entre
-- n y 1 (incluidos). Si el número es inferior a 1, devuelve la lista vacía. 
cuentaRegresiva :: Int -> [Int]
cuentaRegresiva n = if n<1
						then []
						else n : cuentaRegresiva (n-1)

repetir :: Int -> a -> [a]
-- Dado un número n y un elemento e devuelve una lista en la que el elemento e repite n veces.
repetir 0 _ = []
repetir n x = x : repetir (n-1) x

losPrimeros :: Int -> [a] -> [a]
-- Dados un número n y una lista xs, devuelve una lista con los n primeros elementos de xs. Si la lista es vacía, devuelve una lista vacía.
losPrimeros 0 _     = []
losPrimeros _ []    = []
losPrimeros n (x:xs) = x : losPrimeros (n-1) xs
 
sinLosPrimeros :: Int -> [a] -> [a]
-- Dados un número n y una lista xs, devuelve una lista sin los primeros n elementos de lista recibida. Si n es cero, devuelve la lista completa.
sinLosPrimeros _ [] = []
sinLosPrimeros n (x:xs) = if n < 1
                            then (x:xs)
                            else sinLosPrimeros (n-1) xs

{-
3. Registros

1. Denir el tipo de dato Persona, como un nombre y la edad de la persona. Realizar las
siguientes funciones:
-}

data Persona = P  String        Int
--                Nombre        Edad
    deriving (Show)

mayoresA :: Int -> [Persona] -> [Persona]
-- Dados una edad y una lista de personas devuelve a las personas mayores a esa edad.
mayoresA _ []     = []
mayoresA n (p:ps) = if n < (edad p)
                        then p : mayoresA n ps
                        else mayoresA n ps

edad :: Persona -> Int
edad (P _ e) = e

promedioEdad :: [Persona] -> Int
-- Dada una lista de personas devuelve el promedio de edad entre esas personas.                       Precondición: la lista al menos posee una persona.
promedioEdad p = ((edadTotal p) `div` (length p))

edadTotal :: [Persona] -> Int
edadTotal []     = 0
edadTotal (p:ps) = edad p + edadTotal ps

elMasViejo :: [Persona] -> Persona
-- Dada una lista de personas devuelve la persona más vieja de la lista.                                Precondición: la lista al menos posee una persona.
elMasViejo (p:[])   = p
elMasViejo (p:o:ps) = if (edad p) > (edad o) 
                            then elMasViejo (p:ps)
                            else elMasViejo (o:ps)


-- 2. Modicaremos la representación de Entreador y Pokemon de la práctica anterior de la siguiente manera:

data Pokemon = PKM TipoDePokemon Int
    deriving(Show)

data TipoDePokemon = Agua | Fuego | Planta
    deriving(Show)

data Entrenador = E String [Pokemon]
    deriving(Show)

-- Como puede observarse, ahora los entrenadores tienen una cantidad de Pokemon arbitraria.
-- Denir en base a esa representación las siguientes funciones:

cantPokemon :: Entrenador -> Int
-- Devuelve la cantidad de Pokémon que posee el entrenador.
cantPokemon (E _ ps) = length ps

cantPokemonDe :: TipoDePokemon -> Entrenador -> Int
-- Devuelve la cantidad de Pokémon de determinado tipo que posee el entrenador
cantPokemonDe t e = cantPokemonDe' t (pokemones e)

cantPokemonDe' :: TipoDePokemon -> [Pokemon] -> Int
cantPokemonDe' _ []     = 0
cantPokemonDe' t (p:ps) = unoSi(sonMismoTipo t (tipo p)) + cantPokemonDe' t ps

pokemones :: Entrenador -> [Pokemon]
pokemones (E _ ps) = ps

sonMismoTipo :: TipoDePokemon -> TipoDePokemon -> Bool
sonMismoTipo Fuego  Fuego  = True
sonMismoTipo Agua   Agua   = True
sonMismoTipo Planta Planta = True
sonMismoTipo _      _      = False

tipo :: Pokemon -> TipoDePokemon
tipo (PKM t _) = t

cuantosDeTipo_De_LeGananATodosLosDe_:: TipoDePokemon -> Entrenador -> Entrenador -> Int
-- Dados dos entrenadores, indica la cantidad de Pokemon de cierto tipo pertenecientes al
-- primer entrenador, que le ganarían a todos los Pokemon del segundo entrenador.
cuantosDeTipo_De_LeGananATodosLosDe_ t e1 e2 =  cuantosDe_LeGananATodos_ (pokemonesDeTipo t e1) (pokemones e2)

cuantosDe_LeGananATodos_ :: [Pokemon] -> [Pokemon] -> Int
cuantosDe_LeGananATodos_ []     _  = 0
cuantosDe_LeGananATodos_ (p:ps) xs = unoSi(leGanaATodos p xs) + cuantosDe_LeGananATodos_ ps xs

leGanaATodos :: Pokemon -> [Pokemon] -> Bool
leGanaATodos _  []     = True
leGanaATodos p1 (p:ps) = (superaA p1 p) && (leGanaATodos p1 ps)

superaA :: Pokemon -> Pokemon -> Bool
-- Dados dos Pokémon indica si el primero, en base al tipo, es superior al segundo.                         
-- Agua supera a fuego, fuego a planta y planta a agua. Y cualquier otro caso es falso.
superaA p1 p2 = superaA' (tipo p1) (tipo p2)

superaA' :: TipoDePokemon -> TipoDePokemon -> Bool
superaA' Agua   Fuego  = True
superaA' Fuego  Planta = True
superaA' Planta Agua   = True
superaA' _      _      = False

pokemonesDeTipo :: TipoDePokemon -> Entrenador -> [Pokemon]
pokemonesDeTipo t e = pokemonesDeTipo' t (pokemones e)

pokemonesDeTipo' :: TipoDePokemon -> [Pokemon] -> [Pokemon]
pokemonesDeTipo' _ []     = []
pokemonesDeTipo' t (p:ps) = if (sonMismoTipo t (tipo p))
                                then p : pokemonesDeTipo' t ps
                                else pokemonesDeTipo' t ps

esMaestroPokemon :: Entrenador -> Bool
-- Dado un entrenador, devuelve True si posee al menos un Pokémon de cada tipo posible.
esMaestroPokemon e = tienePokemon Agua e && tienePokemon Fuego e && tienePokemon Planta e

tienePokemon :: TipoDePokemon -> Entrenador -> Bool
tienePokemon t (E _ ps) = hayPokemonDe t ps

hayPokemonDe :: TipoDePokemon -> [Pokemon] -> Bool
hayPokemonDe _ []     = False
hayPokemonDe t (p:ps) = sonMismoTipo t (tipo p) || hayPokemonDe t ps

{-
3. El tipo de dato Rol representa los roles (desarollo o management) de empleados IT dentro
de una empresa de software, junto al proyecto en el que se encuentran. Así, una empresa es
una lista de personas con diferente rol. La denición es la siguiente:
-}

data Seniority = Junior | SemiSenior | Senior
    deriving (Show)

data Proyecto = PR String
    deriving (Show)

data Rol = Developer Seniority Proyecto | Management Seniority Proyecto
    deriving (Show)

data Empresa = EMP [Rol]
    deriving (Show)

-- Denir las siguientes funciones sobre el tipo Empresa:

proyectos :: Empresa -> [Proyecto]
-- Dada una empresa denota la lista de proyectos en los que trabaja, sin elementos repetidos.
proyectos (EMP rs) = sinProyectosRepetidos(proyectos' rs)

sinProyectosRepetidos :: [Proyecto] -> [Proyecto]
sinProyectosRepetidos [] = []
sinProyectosRepetidos (pr:prs) = if contieneProyecto pr prs
                                    then sinProyectosRepetidos prs
                                    else pr : sinProyectosRepetidos prs

contieneProyecto :: Proyecto -> [Proyecto] -> Bool
contieneProyecto _ [] = False
contieneProyecto prABuscar (pr:prs) = esElMismoProyecto prABuscar pr || contieneProyecto prABuscar prs

proyectos' :: [Rol] -> [Proyecto]
proyectos' []     = []
proyectos' (r:rs) = proyectoDelRol r : proyectos' rs

proyectoDelRol :: Rol -> Proyecto
proyectoDelRol (Developer  _ p) = p
proyectoDelRol (Management _ p) = p

losDevSenior :: Empresa -> [Proyecto] -> Int
-- Dada una empresa indica la cantidad de desarrolladores senior que posee, que pertecen
-- además a los proyectos dados por parámetro.
losDevSenior (EMP rs) = losDevSenior' rs

losDevSenior' :: [Rol] -> [Proyecto] -> Int
losDevSenior' [] _      = 0
losDevSenior' (r:rs) ps = if (esDevSenior r && trabajaEnAlgunProyecto r ps)
                                then 1 + losDevSenior' rs ps
                                else losDevSenior' rs ps

esDevSenior :: Rol -> Bool
esDevSenior (Developer Senior _)  = True
esDevSenior _                     = False

trabajaEnAlgunProyecto :: Rol -> [Proyecto] -> Bool
trabajaEnAlgunProyecto _ [] = False
trabajaEnAlgunProyecto r (p:ps) = esElMismoProyecto (proyectoDelRol r) p || trabajaEnAlgunProyecto r ps

esElMismoProyecto :: Proyecto -> Proyecto -> Bool
esElMismoProyecto p1 p2 = nombreProyecto p1 == nombreProyecto p2

nombreProyecto :: Proyecto -> String
nombreProyecto (PR nombre) = nombre

cantQueTrabajanEn :: [Proyecto] -> Empresa -> Int
-- Indica la cantidad de empleados que trabajan en alguno de los proyectos dados
cantQueTrabajanEn prs emp = cantQueTrabajanEnAlgun (roles emp) prs

cantQueTrabajanEnAlgun :: [Rol] -> [Proyecto] -> Int
cantQueTrabajanEnAlgun [] _ = 0
cantQueTrabajanEnAlgun (r:rs) prs = unoSi(trabajaEnAlgunProyecto r prs) + cantQueTrabajanEnAlgun rs prs

roles :: Empresa -> [Rol] 
roles (EMP rs) = rs

asignadosPorProyecto :: Empresa -> [(Proyecto, Int)]
-- Devuelve una lista de pares que representa a los proyectos (sin repetir) junto con su
-- cantidad de personas involucradas.
asignadosPorProyecto (EMP rs) = cantProyectos rs

cantProyectos :: [Rol] -> [(Proyecto, Int)]
cantProyectos [] = []
cantProyectos (r:rs) = sumarProyecto (proyectoDelRol r) (cantProyectos rs)

sumarProyecto :: Proyecto -> [(Proyecto, Int)] -> [(Proyecto, Int)]
sumarProyecto p [] = [(p,1)]
sumarProyecto p (pr:prs) = if esElMismoProyecto p (fst pr)
                            then (fst pr,(snd pr)+1) : prs
                            else pr : sumarProyecto p prs

zipSuma :: [Int] -> [Int] -> [Int]
-- Dadas dos listas de int, suma el int de una lista con el oto int de la otra lista segun el indice.
zipSuma xs [] = xs
zipSuma [] ys = ys
zipSuma (x:xs) (y:ys) = x+y : zipSuma xs ys

zipResta :: [Int] -> [Int] -> [Int]
-- Dadas dos listas de int, resta el int de la primer lista con el oto int de la otra lista segun el indice.
zipResta xs [] = xs
zipResta [] ys = negarNumeros ys
zipResta (x:xs) (y:ys) = x-y : zipResta xs ys

negarNumeros :: [Int] -> [Int]
-- Dada una lista de numeros, invierte el signo de cada numero en ella.
negarNumeros [] = []
negarNumeros (x:xs) = (-x) : negarNumeros xs



