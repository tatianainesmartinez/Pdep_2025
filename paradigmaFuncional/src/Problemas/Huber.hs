import Data.List
{-
Una agencia de remises contrata los más eficientes choferes de los que conoce:
el nombre
el kilometraje de su auto
los viajes que tomó
qué condición impone para tomar un viaje

Cada viaje se hace en una fecha particular, lo toma un cliente (queremos saber su nombre y dónde vive) y tiene un costo.

En cuanto a la condición para tomar un viaje
algunos choferes toman cualquier viaje
otros solo toman los viajes que salgan más de $ 200
otros toman aquellos en los que el nombre del cliente tenga más de n letras
y por último algunos requieren que el cliente no viva en una zona determinada
Se pide
(2 puntos) Modelar los TAD cliente, chofer y viaje. 
(2 puntos) Implementar con las abstracciones que crea conveniente las condiciones que cada chofer tiene para tomar un viaje. Debe utilizar en este punto composición y aplicación parcial.
(1 punto) Definir las siguientes expresiones: 
el cliente “Lucas” que vive en Victoria
el chofer “Daniel”, su auto tiene 23.500 kms., hizo un viaje con el cliente Lucas el 20/04/2017 cuyo costo fue $ 150, y toma los viajes donde el cliente no viva en “Olivos”.
la chofer “Alejandra”, su auto tiene 180.000 kms, no hizo viajes y toma cualquier viaje.
(1 punto) Saber si un chofer puede tomar un viaje.
(2 puntos) Saber la liquidación de un chofer, que consiste en sumar los costos de cada uno de los viajes. Por ejemplo, Alejandra tiene $ 0 y Daniel tiene $ 150.

(4 puntos) Realizar un viaje: dado un viaje y una lista de choferes, se pide quefiltre los choferes que toman ese viaje. Si ningún chofer está interesado, no se preocupen: 
el viaje no se puede realizar. 
considerar el chofer que menos viaje tenga. Si hay más de un chofer elegir cualquiera.
efectuar el viaje: esto debe incorporar el viaje a la lista de viajes del chofer. ¿Cómo logra representar este cambio de estado?
(1 punto) Al infinito y más allá
Modelar al chofer “Nito Infy”, su auto tiene 70.000 kms., que el 11/03/2017 hizo infinitos viajes de $ 50 con Lucas y toma cualquier viaje donde el cliente tenga al menos 3 letras. 
Puede ayudarse con esta función:

repetirViaje viaje = viaje : repetirViaje viaje

¿Puede calcular la liquidación de Nito? Justifique.
¿Y saber si Nito puede tomar un viaje de Lucas de $ 500 el 2/5/2017? Justifique. 
(1 punto) Inferir el tipo de la función gōngnéng

gongNeng arg1 arg2 arg3 = max arg1 . head . filter arg2 . map arg3

-}

--1
data Cliente = Cliente String String deriving (Ord,Show,Eq)--nombre, donde vive
data Viaje = Viaje String Cliente Int deriving (Ord,Show,Eq)--fecha, cliente, costo
data Chofer = Chofer String Int [Viaje] Condicion --nombre del remisero, kilometraje del auto, viajes que tomó, condicion que impone para viajar

type Condicion = Viaje -> Bool

--2 
condicionNula :: Condicion
condicionNula _ = True

condicionPrecioMayorA200:: Condicion
condicionPrecioMayorA200 (Viaje _ _ costo) = (>) costo 200 

condicionNombre:: Int -> Condicion
condicionNombre cantidadDeLetras (Viaje _ (Cliente nombre _) _) = ( > cantidadDeLetras) . length $ nombre

condicionZonaDeVivienda :: String -> Condicion
condicionZonaDeVivienda zona (Viaje _ (Cliente _ dondeVive) _) = (==) zona dondeVive

--3
clienteLucas = Cliente "Lucas" "Victoria"
choferDaniel = Chofer "Daniel" 23500 [Viaje "20/04/2017" clienteLucas 150] (condicionZonaDeVivienda "Olivos")
choferAlejandra = Chofer "Alejandra" 180000 [] condicionNula

--4
puedeTomarViaje :: Chofer -> Viaje -> Bool 
puedeTomarViaje chofer viaje = condicionDeUnChofer chofer $ viaje

--5
liquidacionDeUnChofer :: Chofer -> Int
liquidacionDeUnChofer (Chofer _ _ viajes _) = sum . map costoDe $ viajes

costoDe :: Viaje -> Int
costoDe (Viaje _ _ costo) = costo

--6
realizarViaje :: Viaje -> [Chofer] -> Chofer
realizarViaje viaje choferes = efectuarViaje (choferConMenosViajes (filtrarChoferesQueTomanElViaje viaje choferes)) viaje

--a
filtrarChoferesQueTomanElViaje :: Viaje -> [Chofer] -> [Chofer]
filtrarChoferesQueTomanElViaje viaje = filter (flip condicionDeUnChofer $ viaje)

condicionDeUnChofer :: Chofer -> Condicion
condicionDeUnChofer (Chofer _ _ _ condicion) = condicion

--b
choferConMenosViajes :: [Chofer] -> Chofer
choferConMenosViajes (x:xs) = foldl minimoSegunCondicion x xs

minimoSegunCondicion :: Chofer -> Chofer -> Chofer 
minimoSegunCondicion (Chofer nombre1 kilometros1 viajes1 condicion1) (Chofer nombre2 kilometros2 viajes2 condicion2) 
    | viajes1 >= viajes2 = (Chofer nombre1 kilometros1 viajes1 condicion1)
    | otherwise = (Chofer nombre2 kilometros2 viajes2 condicion2) 

--c
efectuarViaje :: Chofer -> Viaje -> Chofer
efectuarViaje (Chofer nombre kilometros viajes condicion) viaje = (Chofer nombre kilometros (viajes ++ [viaje]) condicion) 

--7
repetirViaje viaje = viaje : repetirViaje viaje

--a
choferNitoInfy = Chofer "Nito Infy" 70000 (repetirViaje (Viaje "11/03/2017" clienteLucas 50)) (condicionNombre 3)

--b No, porque es imposible calcular la suma de una lista que nunca termina.

--c Si, se puede. De hecho no involucra a la lista de viajes asi que no hay ningun posible problema, ni siquiera tarda en brindar una respuesta el programa.

--8 inferir el tipo de


gongNeng arg1 arg2 arg3 = max arg1 . head . filter arg2 . map arg3  

--gongNeng arg1 arg2 arg3 = (max arg1) . head . (filter arg2) . (map arg3)
--                               m     .  h   .       f       .     p (x)    

-- ¿Que tiene que recibir map? map recibe (a->b) y [a] mi funcion tiene que recibir algo de tipo [a]
-- arg3 = (a->b)
-- map arg3 [a] nos devuelve algo de tipo [b]
-- ¿Que tiene que recibir filter? filter recibe (b->Bool) y [b]
-- arg2 = (b -> Bool)
-- ¿Que tiene que recibir max? Ord b => b -> b  y devuelve b
-- arg1 = b

--gongNeng :: Ord b => b -> ( b -> Bool) -> (a -> b) -> [a] -> b 

