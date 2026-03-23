{- 
Práctica de ejercicios # 1 - Tipos algebraicos
Estructuras de Datos, Universidad Nacional de Quilmes

----------------------------------------------------------------------------

1. Consejos
Recordar probar las funciones definidas con ejemplos.
Recordar determinar las precondiciones de las funciones que se definen.
Recordar analizar la calidad de las soluciones, controlando:
 que la cantidad de casos sea razonable;
 que la división en subtareas sea adecuada;
 que no haya vicios como "miedo al booleano";
 que los nombres de las subtareas sean descriptivos y significativos.

----------------------------------------------------------------------------

2. Números enteros
1. Dena las siguientes funciones:

-}

-- a) Dado un número devuelve su sucesor
sucesor :: Int -> Int
sucesor x = x+1

-- b) Dados dos números devuelve su suma utilizando la operación +.
sumar :: Int -> Int -> Int
sumar x y = x + y

-- c) Dado dos números, devuelve un par donde la primera componente es la división del primero por el segundo, y la segunda componente es el resto de dicha división. Nota: para obtener el resto de la división utilizar la función mod :: Int -> Int -> Int, provista por Haskell.
divisionYResto :: Int -> Int -> (Int, Int)
divisionYResto n1 n2 = ((n1 `div` n2), (n1 `mod` n2))

-- d) Dado un par de números devuelve el mayor de estos
maxDelPar :: (Int,Int) -> Int
maxDelPar (n1,n2) = if n1 > n2
                        then n1
                        else n2

{- 2. De 4 ejemplos de expresiones diferentes que denoten el número 10, utilizando en cada expresión a todas las funciones del punto anterior.
Ejemplo: maxDePar (divisionYResto (suma 5 5) (sucesor 0))

        maxDelPar (divisionYResto (sumar 100 (sucesor 0)) (sucesor 9))

        maxDelPar (divisionYResto (sumar 10 0) (sucesor 10))

        sumar (fst (divisionYResto (sucesor 19) (sucesor 1))) (snd (divisionYResto 10 10))

        maxDelPar (sucesor 9, sumar (fst (divisionYResto 30 3)) (snd (divisionYResto 10 5)))

----------------------------------------------------------------------------

3. Tipos enumerativos
1. Definir el tipo de dato Dir, con las alternativas Norte, Sur, Este y Oeste. Luego implementar
las siguientes funciones:
-}
data Dir = Norte | Sur | Este | Oeste
    deriving (Show)

-- a) Dada una dirección devuelve su opuesta.
opuesto :: Dir -> Dir
opuesto Norte = Sur
opuesto Sur   = Norte
opuesto Este  = Oeste
opuesto _     = Este

-- b) Dadas dos direcciones, indica si son la misma. Nota: utilizar pattern matching y no ==.
iguales :: Dir -> Dir -> Bool
iguales Norte Norte = True
iguales Sur   Sur   = True
iguales Este  Este  = True
iguales Oeste Oeste = True
iguales _     _     = False

-- c) Dada una dirección devuelve su siguiente, en sentido horario, y suponiendo que no existe la siguiente dirección a Oeste ¿Posee una precondición esta función? ¿Es una función total o parcial? ¿Por qué?
siguiente :: Dir -> Dir
siguiente Norte = Este
siguiente Este  = Sur
siguiente Sur   = Oeste

-- Si poseé una precondicion y es que la direccion pasada como parametro no sea "Oeste", y por ende es una funcion parcial ya que no funciona para todos los casos de Dir.

-- 2. Denir el tipo de dato DiaDeSemana, con las alternativas Lunes, Martes, Miércoles, Jueves, Viernes, Sabado y Domingo. Supongamos que el primer día de la semana es lunes, y el último es domingo. Luego implementar las siguientes funciones:

data DiaDeSemana = Lunes | Martes | Miercoles | Jueves | Viernes | Sabado | Domingo
    deriving (Show)

-- a) Devuelve un par donde la primera componente es el primer día de la semana, y la segunda componente es el último día de la semana.
primeroYUltimoDia :: (DiaDeSemana, DiaDeSemana)
primeroYUltimoDia = (primerDiaDeSemana, ultimoDiaDeSemana)

primerDiaDeSemana :: DiaDeSemana
primerDiaDeSemana = Lunes

ultimoDiaDeSemana :: DiaDeSemana
ultimoDiaDeSemana = Domingo

-- b) Dado un día de la semana indica si comienza con la letra M.
empiezaConM :: DiaDeSemana -> Bool
empiezaConM Martes    = True
empiezaConM Miercoles = True
empiezaConM _         = False 

-- c) Dado dos días de semana, indica si el primero viene después que el segundo. Analizar la calidad de la solución respecto de la cantidad de casos analizados (entre los casos analizados en esta y cualquier subtarea, deberían ser no más de 9 casos).
vieneDespues :: DiaDeSemana -> DiaDeSemana -> Bool
vieneDespues d1 d2 = (numeroDia d1) > (numeroDia d2)

numeroDia :: DiaDeSemana -> Int
numeroDia Domingo = 0
numeroDia Lunes = 1
numeroDia Martes = 2
numeroDia Miercoles = 3
numeroDia Jueves = 4
numeroDia Viernes = 5
numeroDia _ = 6

-- d) Dado un día de la semana indica si no es ni el primer ni el ultimo dia.
estaEnElMedio :: DiaDeSemana -> Bool
estaEnElMedio Lunes   = False
estaEnElMedio Domingo = False
estaEnElMedio _       = True

-- 3. Los booleanos también son un tipo de enumerativo. Un booleano es True o False. Defina las siguientes funciones utilizando pattern matching (no usar las funciones sobre booleanos ya definidas en Haskell):

-- a) Dado un booleano, si es True devuelve False, y si es False devuelve True. En Haskell ya está definida como not.
negar :: Bool -> Bool
negar True = False
negar _    = True

-- b) Dados dos booleanos, si el primero es True y el segundo es False, devuelve False, sino devuelve True. Esta función NO debe realizar doble pattern matching.                                                       Nota: no viene implementada en Haskell.
implica :: Bool -> Bool -> Bool
implica True  q = q
implica _     _     = True

-- c) Dados dos booleanos si ambos son True devuelve True, sino devuelve False.                             Esta función NO debe realizar doble pattern matching. En Haskell ya está definida como &&
yTambien :: Bool -> Bool -> Bool
yTambien True p = p
yTambien _ _ = False

-- d) Dados dos booleanos si alguno de ellos es True devuelve True, sino devuelve False.                    Esta función NO debe realizar doble pattern matching.                                                       En Haskell ya está denida como ||.
oBien :: Bool -> Bool -> Bool
oBien True _ = True
oBien _ p = p

{- 
4. Registros
1. Definir el tipo de dato Persona, como un nombre y la edad de la persona. Realizar las
siguientes funciones:
-}

data Persona = P  String        Int
--                Nombre        Edad
    deriving (Show)

nombre :: Persona -> String
nombre (P n _) = n 

edad :: Persona -> Int
edad (P _ e) = e  

crecer :: Persona -> Persona
-- Aumenta en uno la edad de la persona.
crecer (P n e) = P n (e+1)

cambioDeNombre :: String -> Persona -> Persona
-- Dados un nombre y una persona, devuelve una persona con la edad de la persona y el nuevo nombre.
cambioDeNombre nuevoNombre (P _ e) = P nuevoNombre e

esMayorQueLaOtra :: Persona -> Persona -> Bool
-- Dadas dos personas indica si la primera es mayor que la segunda.
esMayorQueLaOtra p1 p2 = (edad p1) > (edad p2)

laQueEsMayor :: Persona -> Persona -> Persona
-- Dadas dos personas devuelve a la persona que sea mayor.
laQueEsMayor p1 p2 = if (esMayorQueLaOtra p1 p2)
                            then p1
                            else p2

{- 2. Denir los tipos de datos Pokemon, como un TipoDePokemon (agua, fuego o planta) y un
porcentaje de energía; y Entrenador, como un nombre y dos Pokémon. Luego denir las
siguientes funciones:
-}

data Pokemon = PKM TipoDePokemon Int
--                               % de energia
    deriving (Show)

data TipoDePokemon = Agua | Fuego | Planta 
    deriving (Show)

data Entrenador = E String    Pokemon  Pokemon
--                  nombre    pokemon1 pokemon2
    deriving (Show)

superaA :: Pokemon -> Pokemon -> Bool
-- Dados dos Pokémon indica si el primero, en base al tipo, es superior al segundo.                         Agua supera a fuego, fuego a planta y planta a agua. Y cualquier otro caso es falso.
superaA p1 p2 = superaA' (tipo p1) (tipo p2)

superaA' :: TipoDePokemon -> TipoDePokemon -> Bool
superaA' Agua   Fuego  = True
superaA' Fuego  Planta = True
superaA' Planta Agua   = True
superaA' _      _      = False

tipo :: Pokemon -> TipoDePokemon
tipo (PKM t _ ) = t

cantidadDePokemonDe :: TipoDePokemon -> Entrenador -> Int
-- Devuelve la cantidad de Pokémon de determinado tipo que posee el entrenador.
cantidadDePokemonDe t (E _ p1 p2) = unoSi(sonMismoTipo t (tipo p1)) + unoSi(sonMismoTipo t(tipo p2))

cantidadDePokemonDe' :: TipoDePokemon -> [Pokemon] -> Int
cantidadDePokemonDe' _ [] = 0
cantidadDePokemonDe' t (p:ps) = unoSi(sonMismoTipo t (tipo p)) + cantidadDePokemonDe' t ps

pokemones :: Entrenador -> [Pokemon]
pokemones (E _ p1 p2) = p1:p2:[]

sonMismoTipo :: TipoDePokemon -> TipoDePokemon -> Bool
sonMismoTipo Fuego Fuego = True
sonMismoTipo Agua Agua = True
sonMismoTipo Planta Planta = True
sonMismoTipo _ _ = False

unoSi :: Bool -> Int
unoSi True = 1
unoSi _    = 0

juntarPokemon :: (Entrenador, Entrenador) -> [Pokemon]
-- Dado un par de entrenadores, devuelve a sus Pokémon en una lista.
juntarPokemon (e1,e2) = pokemones e1 ++ pokemones e2

{-
5. Funciones polimórcas
1. Dena las siguientes funciones polimórcas:
-}

-- a) Dado un elemento de algún tipo devuelve ese mismo elemento.
loMismo :: a -> a
loMismo x = x

-- b)Dado un elemento de algún tipo devuelve el número 7.
siempreSiete :: a -> Int
siempreSiete _ = 7

-- c) Dadas una tupla, invierte sus componentes.                                                            ¿Por qué existen dos variables de tipo diferentes? Porque una tupla puede tener distintos tipos de elementos.
swap :: (a,b) -> (b, a)
swap (a,b) = (b,a)

-- 2. Responda la siguiente pregunta: ¿Por qué estas funciones son polimórficas?
-- Estas funciones son polimorficas porque funcionan independientemente del tipo del elemento que reciban como parametro.

{-
6. Pattern matching sobre listas
1. Defina las siguientes funciones polimórficas utilizando pattern matching sobre listas (no
utilizar las funciones que ya vienen con Haskell):
-}

-- 2. Dada una lista de elementos, si es vacía devuelve True, sino devuelve False.                          Definida en Haskell como null. 
estaVacia :: [a] -> Bool
estaVacia [] = True
estaVacia _  = False

-- 3. Dada una lista devuelve su primer elemento. !!                                                    Definida en Haskell como head.
elPrimero :: [a] -> a
elPrimero (x:_) = x

-- 4. Dada una lista devuelve esa lista menos el primer elemento.                                        Definida en Haskell como tail.
sinElPrimero :: [a] -> [a]
sinElPrimero [] = []
sinElPrimero (_:xs) = xs

-- 5. Dada una lista devuelve un par, donde la primera componente es el primer elemento de la lista, y la segunda componente es esa lista pero sin el primero.

splitHead :: [a] -> (a, [a])
splitHead (x:xs) = (x,xs)



