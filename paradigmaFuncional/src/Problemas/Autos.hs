{-Queremos armar un programa que nos permita simular unas fantásticas carreras de autos en las cuales cada vehículo avanza tan rápido como puede para consagrarse campeón, 
aprovechando del uso de algunos poderes especiales (o power ups) que encuentren a lo largo del trayecto para sacar ventaja por sobre los demás autos.
De cada auto conocemos su color (que nos servirá para identificarlo durante el desarrollo de la carrera), la velocidad a la que está yendo y la distancia que recorrió, 
ambos valores de tipo entero.
De la carrera sólo nos interesa el estado actual de los autos que están participando, lo cual nos permitirá analizar cómo viene cada uno, y posteriormente procesar aquellos 
eventos que se den en la carrera para determinar el resultado de la misma.

Teniendo en cuenta lo descrito anteriormente se pide resolver los siguientes puntos:
Declarar los tipos Auto y Carrera como consideres convenientes para representar la información indicada y definir funciones para resolver los siguientes problemas:

Saber si un auto está cerca de otro auto, que se cumple si son autos distintos y la distancia que hay entre ellos (en valor absoluto) es menor a 10.
Saber si un auto va tranquilo en una carrera, que se cumple si no tiene ningún auto cerca y les va ganando a todos (por haber recorrido más distancia que los otros).
Conocer en qué puesto está un auto en una carrera, que es 1 + la cantidad de autos de la carrera que le van ganando.
Desarrollar las funciones necesarias para manipular el estado de los autos para que sea posible:
Hacer que un auto corra durante un determinado tiempo. Luego de correr la cantidad de tiempo indicada, la distancia recorrida por el auto debería ser equivalente a la distancia que 
llevaba recorrida + ese tiempo * la velocidad a la que estaba yendo.
A partir de un modificador de tipo Int -> Int, queremos poder alterar la velocidad de un auto de modo que su velocidad final sea la resultante de usar dicho modificador con su velocidad actual.
Usar la función del punto anterior para bajar la velocidad de un auto en una cantidad indicada de modo que se le reste a la velocidad actual la cantidad indicada, y como mínimo quede en 0, ya 
que no es válido que un auto quede con velocidad negativa.
Como se explicó inicialmente sobre las carreras que queremos simular, los autos que participan pueden gatillar poderes especiales a los que denominamos power ups.
Estos poderes son variados y tienen como objetivo impactar al estado general de la carrera, ya sea afectando al auto que lo gatilló y/o a sus contrincantes dependiendo de qué poder se trate.

Nota: disponemos de una función afectarALosQueCumplen :: (a -> Bool) -> (a -> a) -> [a] -> [a] que puede ser de utilidad para manipular el estado de la carrera. Ver pág. 2 para más detalles.
Inicialmente queremos poder representar los siguientes power ups, pero debería ser fácil incorporar más power ups a futuro para enriquecer nuestro programa:
terremoto: luego de usar este poder, los autos que están cerca del que gatilló el power up bajan su velocidad en 50.
miguelitos: este poder debe permitir configurarse con una cantidad que indica en cuánto deberán bajar la velocidad los autos que se vean afectados por su uso. Los autos a afectar son aquellos 
a los cuales el auto que gatilló el power up les vaya ganando.
jet pack: este poder debe afectar, dentro de la carrera, solamente al auto que gatilló el poder. El jet pack tiene un impacto que dura una cantidad limitada de tiempo, el cual se espera 
poder configurar.
Cuando se activa el poder del jet pack, el auto afectado duplica su velocidad actual, luego corre durante el tiempo indicado y finalmente su velocidad vuelve al valor que tenía antes de 
que se active el poder.
Por simplicidad, no se espera que los demás autos que participan de la carrera también avancen en ese tiempo.

Como se mencionó anteriormente, disponemos de la siguiente función para usar dentro de la resolución:

A partir de todo lo construido hasta ahora queremos finalmente simular una carrera, para lo cual se provee una lista de eventos, que son funciones que permiten ir de un estado de la carrera 
al siguiente, y el estado inicial de la carrera a partir del cual se producen dichos eventos. Con esta información buscamos generar una “tabla de posiciones”, que incluye la información de en 
qué puesto quedó cada auto asociado al color del auto en cuestión.
Se pide:

Desarrollar la función:
simularCarrera :: Carrera -> [Carrera -> Carrera] -> [(Int, Color)]
que permita obtener la tabla de posiciones a partir del estado final de la carrera, el cual se obtiene produciendo cada evento uno detrás del otro, partiendo del estado de la carrera recibido.
Desarrollar las siguientes funciones de modo que puedan usarse para generar los eventos que se dan en una carrera:
correnTodos que hace que todos los autos que están participando de la carrera corran durante un tiempo indicado.
usaPowerUp que a partir de un power up y del color del auto que gatilló el poder en cuestión, encuentre el auto correspondiente dentro del estado actual de la carrera para usarlo y produzca 
los efectos esperados para ese power up.
Mostrar un ejemplo de uso de la función simularCarrera con autos de colores rojo, blanco, azul y negro que vayan inicialmente a velocidad 120 y su distancia recorrida sea 0, de modo que
ocurran los siguientes eventos:
- todos los autos corren durante 30 segundos
- el azul usa el power up de jet pack por 3 segundos
- el blanco usa el power up de terremoto
- todos los autos corren durante 40 segundos
- el blanco usa el power up de miguelitos que reducen la velocidad en 20
- el negro usa el power up de jet pack por 6 segundos
- todos los autos corren durante 10 segundos

En base a tu solución, responder:
Si se quisiera agregar un nuevo power up, un misil teledirigido, que para poder activarlo se deba indicar el color del auto al que se quiere impactar, ¿la solución actual lo permite o sería necesario cambiar algo de lo desarrollado en los puntos anteriores? Justificar.
Si una carrera se conformara por infinitos autos, ¿sería posible usar las funciones del punto 1b y 1c de modo que terminen de evaluarse? Justificar.
-}

--1
data Auto = Auto String Int Int deriving (Ord,Show,Eq) --color velocidad distancia
data Carrera = Carrera [Auto]  deriving (Ord,Show,Eq) --autos en orden reconocibles por color

--a
estaCerca :: Auto -> Auto -> Bool
estaCerca (Auto color1 _ distancia1) (Auto color2 _ distancia2) = color1 /= color2 &&  abs (distancia1 - distancia2) <= 10

--b
vaTranquilo :: Auto -> Carrera -> Bool
vaTranquilo auto (Carrera autos) = not . any (estaCerca auto) $ autos

--c
puestoDeUnAuto :: Auto -> Carrera -> Int
puestoDeUnAuto auto (Carrera autos) = 1 + length (filter (masAdelantadoQue auto) autos)

masAdelantadoQue :: Auto -> Auto -> Bool
masAdelantadoQue (Auto _ _ d1) (Auto _ _ d2) = d1 < d2

--2
--a
autoCorre ::  Int -> Auto -> Auto 
autoCorre tiempo (Auto color velocidad distancia) = Auto color velocidad (distancia + tiempo * velocidad)

--b
--i
type ModificadorVelocidad = Int -> Int

alterarVelocidad :: Auto -> ModificadorVelocidad -> Auto
alterarVelocidad (Auto color velocidad distancia) modificador = (Auto color (modificador velocidad) distancia) 

--ii
bajarVelocidad ::  Int -> Auto  -> Auto
bajarVelocidad desaceleracion  (Auto color velocidad distancia) 
    | velocidad <= desaceleracion = (Auto color 0 distancia)
    | otherwise = alterarVelocidad (Auto color velocidad distancia) (desacelerar desaceleracion)

desacelerar :: Int -> Int -> Int
desacelerar velocidad desaceleracion = velocidad - desaceleracion

--3
type PowerUp = Carrera -> Auto -> Carrera

afectarALosQueCumplen :: (a -> Bool) -> (a -> a) -> [a] -> [a]  --en realidad creo que esto da vuelta la lista
afectarALosQueCumplen criterio efecto lista = (map efecto . filter criterio) lista ++ filter (not.criterio) lista

terremoto :: PowerUp
terremoto (Carrera autos) autoTirador = Carrera (afectarALosQueCumplen (estaCerca autoTirador) (bajarVelocidad 50) autos)

miguelitos :: Int -> PowerUp
miguelitos cantidad (Carrera autos) autoTirador = Carrera (afectarALosQueCumplen (masAdelantadoQue autoTirador) (bajarVelocidad cantidad) autos)

jetPack :: Int -> PowerUp
jetPack tiempo (Carrera autos) autoTirador  = Carrera (afectarALosQueCumplen (==autoTirador) (autoCorre tiempo) autos)

--4
--a

type Color = String

simularCarrera :: Carrera -> [Carrera -> Carrera] -> [(Int, Color)] --tabla de posiciones del estado final de la carrera.
simularCarrera carrera eventos = tablaDePosiciones (procesarEventos eventos carrera)  --lo de () va a devolver una nueva carrera pero yo quiero que me devuelva la tabla de posiciones

procesarEventos :: [Carrera -> Carrera] -> Carrera -> Carrera
procesarEventos eventos carrera = foldl (\c f -> f c) carrera eventos --pasa que aca tengo que ver que evento es para que auto no? Ah creo que no, porque ya el evento determina a quien va aplicado


tablaDePosiciones :: Carrera -> [(Int,Color)]
tablaDePosiciones (Carrera autos) = map (puestosYColores (Carrera autos)) autos

puestosYColores :: Carrera -> Auto -> (Int,Color)
puestosYColores carrera auto = (puestoDeUnAuto auto carrera, colorDe auto)

--b

correnTodos:: Int -> Carrera -> Carrera --hace que todos los autos corran durante un tiempo indicado
correnTodos tiempo (Carrera autos)  = Carrera (map (autoCorre tiempo) autos)

usaPowerUp :: PowerUp -> String -> Carrera -> Carrera
usaPowerUp poder colorAuto (Carrera autos) = poder (Carrera autos) (buscarAuto colorAuto autos)

buscarAuto :: String -> [Auto] -> Auto
buscarAuto color (x:xs)
  | esDeColor color x = x
  | otherwise = buscarAuto color xs

esDeColor :: String -> Auto -> Bool
esDeColor c (Auto c2 _ _) = c == c2

colorDe :: Auto -> String
colorDe (Auto color _ _) = color

----------------------------------------------------------------------
--c
ejemplosDeUso = simularCarrera (Carrera [Auto "rojo" 120 0 , Auto "blanco" 120 0 , Auto "azul" 120 0 , Auto "negro" 120 0]) [correnTodos 30, usaPowerUp (jetPack 3) "azul", usaPowerUp terremoto "blanco", correnTodos 40, usaPowerUp (miguelitos 20) "blanco", usaPowerUp (jetPack 6) "negro", correnTodos 10 ]


--Problema: decidi no ordenar la lista de Autos y creo que me los devuelve desordenados por eso. Lo raro es que me los devuelve ordenados al reves, es coincidencia?


--5 a) Si, podria, tendria tipo String -> PowerUp o aun mejor, Color -> PowerUp
--5 b) No, la funcion del punto 1b si sería posible usarla, solo si hay un auto que cumpla, porque al usar not any cuando encuentre una que cumpla va a cortar, sin embargo, la funcion del punto 1c que usa length no va a poder devolver un resultado. 
--Esto es gracias a la evaluación perezosa, any es capaz de retornar True si se encuentra alguno que cumpla la condición indicada
