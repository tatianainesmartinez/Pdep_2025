type Persona = (Int, Float, Float)  -- Edad, Peso, Tonificación

-- Definición de personas
pancho :: Persona
pancho = (40, 120, 1)

andres :: Persona
andres = (22, 80, 6)

-- Accesores de los campos
edad :: Persona -> Int
edad (e, _, _) = e

peso :: Persona -> Float
peso (_, p, _) = p

tonificacion :: Persona -> Float
tonificacion (_, _, t) = t

-- Tipo de ejercicio
type Ejercicio = Int -> Persona -> Persona

-- Función relax (no cambia a la persona)
relax :: Ejercicio
relax minutos unaPersona = unaPersona


-----------------------------------------------------------------------------------1----------------------------------------------------------------------------------------------------------
-- Función que determina si una persona es saludable
saludable :: Persona -> Bool
saludable unaPersona = (not . obeso $ unaPersona) && ((> 5) . tonificacion $ unaPersona)

-- Función para verificar si una persona está obesa
obeso :: Persona -> Bool
obeso = (> 100) . peso

-----------------------------------------------------------------------------------2----------------------------------------------------------------------------------------------------------
-- Funcion para hacer que alguien baje de peso en base a una cantidad de calorias

quemarCalorias :: Float -> Persona -> Persona
quemarCalorias cantDeCalorias unaPersona
    | obeso unaPersona = bajarDePeso (cantDeCalorias / 150) unaPersona
    | edad unaPersona > 30 && cantDeCalorias > 200 = bajarDePeso 1 unaPersona
    | otherwise = bajarDePeso (cantDeCalorias / (peso unaPersona * fromIntegral (edad unaPersona))) unaPersona

bajarDePeso :: Float -> Persona -> Persona
bajarDePeso bajar unaPersona = ( edad unaPersona, peso unaPersona - bajar, tonificacion unaPersona)

-----------------------------------------------------------------------------------3----------------------------------------------------------------------------------------------------------
--LA CINTA:  quema 1cal por velocidad promedio POR MINUTO 

caminata :: Ejercicio
caminata tiempo = cinta 5

cinta :: Float -> Persona -> Persona
cinta = quemarCalorias

entrenamientoEnCinta :: Ejercicio      -- en teoria este promedio esta mal pq hay un problema de tipos
entrenamientoEnCinta tiempo = cinta ((6 + 6 + fromIntegral tiempo/5)/2)

pesas :: Float -> Ejercicio
pesas unPeso tiempo unaPersona
    | tiempo > 10 = tonificar (unPeso/10) unaPersona
    | otherwise = unaPersona

tonificar :: Float -> Persona -> Persona
tonificar sumar unaPersona = (edad unaPersona, peso unaPersona, tonificacion unaPersona + sumar)

colina :: Float -> Ejercicio
colina inclinacion tiempo = quemarCalorias (2 * fromIntegral tiempo * inclinacion)

-- La montaña son 2 colinas sucesivas (cada una con la mitad de duración respecto de los minutos totales indicados), donde la segunda colina tiene una inclinación de 3 más que la inclinación inicial elegida. Además de hacer perder peso por las calorías quemadas por las colinas, este ejercicio incrementa en una unidad la tonificación de la persona.

montania :: Float -> Ejercicio
montania inclinacion tiempo = tonificar 1 . colina (inclinacion + 3) (div tiempo 2) . colina inclinacion (div tiempo 2)

-----------------------------------------------------------------------------------4----------------------------------------------------------------------------------------------------------
--a
type Rutina = (String, Float, [Ejercicio])  -- nombre, duracion total, lista de ejercicios especificos

nombre :: Rutina -> String
nombre (n, _, _) = n

duracion :: Rutina -> Float
duracion (_,d,_) = d

ejercicios :: Rutina -> [Ejercicio]
ejercicios (_,_,e) = e

--resuelto con fold 
realizarRutina ::  Rutina -> Persona -> Persona
realizarRutina unaRutina unaPersona = foldl (hacerEjercicio (cantidadDeMinutos unaRutina)) unaPersona (ejercicios unaRutina)     --cantidadDeMinutos = duracionTotal / cantidadDeEjericicios

cantidadDeMinutos :: Rutina -> Int
cantidadDeMinutos unaRutina = floor (duracion unaRutina / fromIntegral (length (ejercicios unaRutina)))

hacerEjercicio :: Int-> Persona -> Ejercicio -> Persona
hacerEjercicio minutos unaPersona unEjercicio = unEjercicio minutos unaPersona

--resuelto con recursividad 
realizarRutina' :: Rutina -> Persona -> Persona
realizarRutina'  (_, _, []) unaPersona = unaPersona
realizarRutina'  unaRutina unaPersona =
    realizarRutina'  (nombre unaRutina, duracion unaRutina, tail.ejercicios $ unaRutina) (hacerEjercicio (cantidadDeMinutos unaRutina) unaPersona (head. ejercicios $ unaRutina))

--b Dada una rutina y una persona, obtener el resumen de rutina que es una tupla con el nombre de la misma, los kilos perdidos y la tonificación ganada por la persona al realizarla.

resumenDeRutina :: Rutina -> Persona -> (String, Float, Float)         --nombre, kilos perdidos, tonificacion ganada
resumenDeRutina unaRutina unaPersona = (nombre unaRutina , kilosPerdidos unaPersona unaRutina, tonificacionGanada unaPersona unaRutina)

kilosPerdidos :: Persona -> Rutina -> Float
kilosPerdidos unaPersona unaRutina = peso (realizarRutina unaRutina unaPersona) - peso unaPersona

tonificacionGanada :: Persona -> Rutina -> Float
tonificacionGanada unaPersona unaRutina = tonificacion (realizarRutina unaRutina unaPersona) - tonificacion unaPersona

--5 Dada una lista de rutinas, obtener un resumen de todas las que (individualmente) pueden llevar a una persona dada a estar saludable. Resolver usando composición, aplicación parcial y orden superior.

resumen :: [Rutina] -> Persona -> [Rutina]
resumen unasRutinas unaPersona = filter (laVuelveSaludable unaPersona) unasRutinas 

laVuelveSaludable :: Persona -> Rutina -> Bool
laVuelveSaludable unaPersona unaRutina = saludable . realizarRutina unaRutina $ unaPersona 