--Funcional 1: Primeros ejercicios

--punto 1 devuelve true si un numero es multiplo de 3
esMultiploDeTres :: Int -> Bool
esMultiploDeTres numero = numero `mod` 3 == 0   --tmb se puede escribir esMultiploDeTres = (== 0) . (mod 3) 

--punto 2 devuelve true si el segundo es multiplo del primero ( ej ingresa 12 y 3 y es true pq 12 es multiplo de 3)
esMultiploDe :: Int -> Int -> Bool
esMultiploDe numero1 numero2 = numero2 `mod` numero1 == 0  --tmb se puede escribir esMultiploDe numero1 = (==0) . (mod numero1) 

--recibe num y lista si el numero es multiplo de alguno de la lista


--punto 3 devuelve el cubo de un numero
cubo :: Int -> Int
cubo numero = numero * numero * numero 

--punto 4 devuelve el area de un rectangulo
area :: Int -> Int -> Int
area base altura = base * altura

--punto 5 indica si un año es bisiesto
esBisiesto :: Int -> Bool
esBisiesto numero = esMultiploDe 400 numero || ( esMultiploDe 4 numero && not (esMultiploDe 100 numero) )

--punto 6 pasa una temp de Celsius a Fahrenheit

celsiusToFahr :: Float -> Float 
celsiusToFahr celsius = celsius * 1.8 + 32.0

--punto 7 pasa una temp de Fahrenheit a Celsius

fahrToCelsius :: Float -> Float
fahrToCelsius fahr = (fahr - 32.0) / 1.8

--punto 8 indica True si la temp en fahr es menor a 8 grados en Celsius

haceFrioF :: Float -> Bool
haceFrioF fahr= fahrToCelsius fahr < 8.0

--punto 9 devuelve el minimo comun multiplo. El gcd lit hace eso

mcm :: Float -> Float -> Float 
mcm numero1 numero2 = numero1 * numero2 / fromIntegral (gcd (round numero1) (round numero2))

--punto 10: ya empiezan los problemas
--a toma los tres valores y devuelve la diferencia entre el más alto y el más bajo
dispersion :: (Ord a, Num a) => a -> a -> a -> a 
dispersion medicionDia1 medicionDia2 medicionDia3 = maxDe3 medicionDia1 medicionDia2 medicionDia3 - minDe3 medicionDia1 medicionDia2 medicionDia3

maxDe3 :: (Ord a, Num a) => a -> a -> a -> a 
maxDe3 numero1 numero2 numero3 = max (max numero1 numero2) numero3

minDe3 :: (Ord a, Num a) => a -> a -> a -> a 
minDe3 numero1 numero2 numero3 = min (min numero1 numero2) numero3

--b
diasParejos :: (Ord a, Num a) => a -> a -> a -> Bool 
diasParejos medicionDia1 medicionDia2 medicionDia3 = dispersion medicionDia1 medicionDia2 medicionDia3 < 30

diasLocos :: (Ord a, Num a) => a -> a -> a -> Bool 
diasLocos medicionDia1 medicionDia2 medicionDia3 = dispersion medicionDia1 medicionDia2 medicionDia3 > 100

diasNormales :: (Ord a, Num a) => a -> a -> a -> Bool 
diasNormales medicionDia1 medicionDia2 medicionDia3 = not (diasLocos medicionDia1 medicionDia2 medicionDia3 || diasParejos medicionDia1 medicionDia2 medicionDia3)
 
--punto 11 . El peso de un pino se puede calcular a partir de la altura así: 3 kg x cm hasta 3 metros, 2 kg x cm arriba de los 3 metros. le sirven árboles de entre 400 y 1000 kilos
--a
pesoPino :: (Ord a , Num a) => a -> a
pesoPino altura = altura * 3 + (max (altura - 3) 0)* 2

--b
esPesoUtil ::(Ord a , Num a) => a-> Bool
esPesoUtil peso = peso >= 400 && peso <= 1000

--c 
sirvePino :: (Ord a , Num a) => a -> Bool
sirvePino altura = esPesoUtil . pesoPino $ altura


{-!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!-}


--Funcional 2: Aplicación Parcial y Composición
--Aplicación parcial
--1 
siguiente :: Int -> Int
siguiente = (+1)     -- no se le pone siguiente numero = numero +1 mas 1 ya es funcion 

--2
mitad :: Int -> Float
mitad = (/2) . fromIntegral

--3
inversa :: Float -> Float
inversa = (1/) 

--4
triple :: Int -> Int
triple = (*3)

--5
esNumeroPositivo :: Int -> Bool
esNumeroPositivo = (>0)
--Composición

--6 Aplicacion parcial + composicion: devuelve true si el segundo es multiplo del primero
esMultiploDeV2 :: Int -> Int -> Bool
esMultiploDeV2 numero =  (== 0) . (`mod` numero) 

--7 parcial + composicion devuelve true si el año es bisiesto
-- esBisiesto numero = esMultiploDe 400 numero || esMultiploDe 4 numero && not (esMultiploDe 100 numero)

esBisiestoV2 :: Int -> Bool
esBisiestoV2 anio = multiploDe400 anio || multiploDe4 anio && (not . multiploDe100 $ anio)

multiploDe400 :: Int -> Bool
multiploDe400 numero= esMultiploDe 400 numero

multiploDe4 :: Int -> Bool
multiploDe4 numero= esMultiploDe 4 numero 

multiploDe100 :: Int -> Bool
multiploDe100 numero = esMultiploDe 100 numero 


--8 Resolver la función inversaRaizCuadrada/1, que da un número n devolver la inversa su raíz cuadrada. 
-- Nota: Resolverlo utilizando la función inversa Ej. 2.3, sqrt y composición.

inversaRaizCuadrada :: Int -> Float
inversaRaizCuadrada numero = 1 / (sqrt . fromIntegral $ numero)


--9 Definir una función incrementMCuadradoN, que invocándola con 2 números m y n, incrementa un valor m al cuadrado de n. Incrementa 2 al cuadrado de 3, da como resultado 11. 
--Nota: Resolverlo utilizando aplicación parcial y composición. 
--n al cuadrado + m

incrementMCuadradoN :: Int -> Int -> Int
incrementMCuadradoN = (+) . (^2)

--10 Definir una función esResultadoPar/2, que invocándola con número n y otro m, devuelve true si el resultado de elevar n a m es par.

esResultadoParV2 :: Int -> Int -> Bool
esResultadoParV2 m n = even . (^n) $ m


{-!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!-}


--Funcional 3: Tuplaas
--1 Definir las funciones fst3, snd3, trd3, que dada una tupla de 3 elementos devuelva el elemento correspondiente
fst3 :: (a,b,c) -> a
fst3 (x,y,z) = x

snd3 :: (a,b,c) -> b
snd3 (x,y,z) = y

trd3 :: (a,b,c) -> c
trd3 (x,y,z) = z

--2 Definir la función aplicar, que recibe como argumento una tupla de 2 elementos con funciones y un entero, me devuelve como resultado una tupla 
--con el resultado de aplicar el elemento a cada una de la funciones.
aplicar:: (Int-> a , Int -> b ) -> Int -> (a , b)
aplicar (funcion1, funcion2) numero = (funcion1 numero, funcion2 numero) 

--3 Definir la función cuentaBizarra, que recibe un par y: si el primer elemento es mayor al segundo devuelve la suma, si el segundo le lleva más 
--de 10 al primero devuelve la resta 2do – 1ro, y si el segundo es más grande que el 1ro pero no llega a llevarle 10, devuelve el producto

cuentaBizarra :: (Ord a, Num a) => (a,a) -> a
cuentaBizarra (numero1, numero2)
    | numero1 > numero2 = numero1 + numero2
    | numero2-numero1 > 10 = numero2 - numero1
    | numero2 > numero1 = numero1*numero2

--4 Representamos las notas que se sacó un alumno en dos parciales mediante un par (nota1,nota2), p.ej. un patito en el 1ro y un 7 en el 2do se representan mediante el par (2,7). 
--a Definir la función esNotaBochazo, recibe un número y devuelve True si no llega a 6, False en caso contrario. No vale usar guardas.

esNotaBochazo :: (Ord a , Num a) => a -> Bool 
esNotaBochazo nota = nota <6

--b Definir la función aprobo, recibe un par e indica si una persona que se sacó esas notas aprueba. Usar esNotaBochazo. 

aprobo' :: (Ord a, Num a) => (a,a) -> Bool
aprobo' (nota1, nota2) = not (esNotaBochazo nota1 || esNotaBochazo nota2)

--c Definir la función promociono, que indica si promocionó, para eso tiene las dos notas tienen que sumar al menos 15 y además haberse sacado al menos 7 en cada parcial. 

promociono :: (Ord a, Num a) => (a,a) -> Bool
promociono (nota1,nota2)= (nota1 + nota2) >= 15 && nota1>=7 && nota2>=7

--d Escribir una consulta que dado un par indica si aprobó el primer parcial, usando esNotaBochazo y composición. La consulta tiene que tener esta forma
aproboPrimerParcial :: (Ord a, Num a) => (a,a) -> Bool
aproboPrimerParcial (nota1,nota2) = not . esNotaBochazo $ nota1   --o tmb aproboPrimerParcial tupla = not. esNotaBochazo $ fst tupla

--5 Siguiendo con el dominio del ejercicio anterior, tenemos ahora dos parciales con dos recuperatorios, lo representamos mediante un par de pares ((parc1,parc2),(recup1,recup2)).
--Si una persona no rindió un recuperatorio, entonces ponemos un "-1" en el lugar correspondiente. 
--a Definir la función notasFinales que recibe un par de pares y devuelve el par que corresponde a las notas finales del alumno para el 1er y el 2do parcial

notasFinales :: (Ord a, Num a) => ((a,a),(a,a)) -> (a,a)
notasFinales ((nota1,nota2), (recu1, recu2)) = (max nota1 recu1, max nota2 recu2)

--b Escribir la consulta que indica si un alumno cuyas notas son ((2,7),(6,-1)) recursa o no. O sea, la respuesta debe ser True si recursa. Usar las funciones definidas 
--en este punto y el anterior, y composición

recursa :: (Ord a, Num a) => ((a,a),(a,a)) -> Bool
recursa ((nota1,nota2), (recu1, recu2)) = not. aprobo' . notasFinales $ ((nota1,nota2), (recu1, recu2))

--c Escribir la consulta que indica si un alumno cuyas notas son ((2,7),(6,-1)) recuperó el primer parcial. Usar composición.

recuperoPrimerParcial:: (Ord a, Num a) => ((a,a),(a,a)) -> Bool
recuperoPrimerParcial ((nota1,nota2), (recu1, recu2)) = (aproboPrimerParcial . notasFinales $ ((nota1,nota2), (recu1, recu2)) ) && recu1>nota1

--d Definir la función recuperoDeGusto que dado el par de pares que representa a un alumno, devuelve True si el alumno, pudiendo promocionar con los parciales 
-- (o sea sin recup.), igual rindió al menos un recup. No usar pattern matching. Manejarse con fst y snd.

recuperoDeGusto :: (Ord a, Num a) => ((a,a),(a,a)) -> Bool
recuperoDeGusto notas = (promociono . fst $ notas) && (recupero . snd $ notas)

recupero :: (Ord a, Num a) => (a,a) -> Bool
recupero notasRecu = (fst notasRecu /= (-1)) || (snd notasRecu /= (-1))

--6 Definir la función esMayorDeEdad, que dada una tupla de 2 elementos (persona, edad) me devuelva True si es mayor de 21 años y False en caso contrario.
-- Definir la función utilizando aplicación parcial y composición.

esMayorDeEdad :: ( String, Int) -> Bool
esMayorDeEdad = (>=21). snd

--7 Definir la función calcular, que recibe una tupla de 2 elementos, si el primer elemento es par lo duplica, sino lo deja como está y con el segundo elemento 
--en caso de ser impar le suma 1 y si no deja esté último como esta. Resolverlo utilizando aplicación parcial y composición. 

calcular :: (Int,Int) -> (Int,Int)
calcular funcion = ((procesarPrimero. fst $ funcion) , (procesarSegundo . snd $ funcion))

procesarPrimero :: Int -> Int
procesarPrimero numero1
    | odd numero1 = numero1 
    | otherwise = (*2) numero1

procesarSegundo :: Int -> Int
procesarSegundo numero2
    | even numero2= numero2 
    | otherwise = (+1) numero2

--no se si esta bien asi

{-!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!-}


--Funcional 4: Listas + Orden superior
--Listas

--1 Definir una función que sume una lista de números. 
sumaLista :: Num a => [a] -> a
sumaLista lista = sum lista

--2 
--a Definir la función promedioFrecuenciaCardiaca, que devuelve el promedio de la frecuencia cardíaca. 

promedioFrecuenciaCardiaca :: [Int] -> Float
promedioFrecuenciaCardiaca frecuencia = fromIntegral (sum frecuencia) / fromIntegral (length frecuencia)

--b Definir la función frecuenciaCardiacaMinuto/1, que recibe m que es el minuto en el cual quiero conocer la frecuencia cardíaca, m puede ser a los 10, 20, 30 ,40,..hasta 60. Vale definir una función auxiliar para conocer el número de muestra. 
numeroMuestra :: Int -> Int
numeroMuestra minuto = minuto `div` 10

frecuenciaCardiacaMinuto ::  Int -> [Int]-> Int
frecuenciaCardiacaMinuto minuto lista = lista !! numeroMuestra minuto

--c Definir la función frecuenciasHastaMomento/1, devuelve el total de frecuencias que se obtuvieron hasta el minuto m.
frecuenciasHastaMomento :: Int -> [Int] -> [Int]
frecuenciasHastaMomento minuto lista = take (numeroMuestra minuto + 1) lista--es minuto+1 pq take toma las primeras n elementos

--3 Definir la función esCapicua/1, si data una lista de listas, me devuelve si la concatenación de las sublistas es una lista capicua Ayuda: Utilizar concat/1, reverse/1. 

esCapicua :: Eq a => [[a]] -> Bool 
esCapicua lista = concat lista == ( reverse . concat $ lista )

--4 Se tiene información detallada de la duración en minutos de las llamadas que se llevaron a cabo en un período determinado, discriminadas en horario normal y horario reducido. 

--a Definir la función cuandoHabloMasMinutos, devuelve en que horario se habló más cantidad de minutos, en el de tarifa normal o en el reducido. 
cuandoHabloMasMinutos :: ((String,[Int]),(String,[Int])) -> String
cuandoHabloMasMinutos (horarioReducido, horarioNormal) 
    | (sum . snd $ horarioReducido) < (sum . snd $ horarioNormal) = fst horarioNormal
    | otherwise = fst horarioReducido

--b Definir la función cuandoHizoMasLlamadas, devuelve en que franja horaria realizó más cantidad de llamadas, en el de tarifa normal o en el reducido
cuandoHizoMasLlamadas :: ((String,[Int]),(String,[Int])) -> String
cuandoHizoMasLlamadas (horarioReducido, horarioNormal)
    | (length . snd $ horarioReducido) < (length . snd $ horarioNormal) = fst horarioNormal
    | otherwise = fst horarioReducido

--Orden Superior TUPLAS

--1 Definir la función existsAny/2, que dadas una función booleana y una tupla de tres elementos devuelve True si existe algún elemento de la tupla que haga verdadera la función. 

existsAny :: Ord a => ( a -> Bool) -> (a,a,a) -> Bool
existsAny funcion (elem1, elem2, elem3) = funcion elem1 || funcion elem2 || funcion elem3 

--2 Definir la función mejor/3, que recibe dos funciones y un número, y devuelve el resultado de la función que dé un valor más alto. 

mejor :: (Ord a , Num a ) => ( a -> a ) -> ( a -> a ) -> a -> a 
mejor funcion1 funcion2 numero = max (funcion1 numero) (funcion2 numero)

cuadrado :: Num a => a -> a
cuadrado numero = numero * numero

--3 Definir la función aplicarPar/2, que recibe una función y un par, y devuelve el par que resulta de aplicar la función a los elementos del par
aplicarPar :: Ord a => ( a -> b ) -> ( a , a ) -> ( b , b )
aplicarPar funcion tupla = (funcion . fst $ tupla , funcion . snd $ tupla )

doble :: Num a => a -> a 
doble numero = numero * 2 

--4 Definir la función parDeFns/3, que recibe dos funciones y un valor, y devuelve un par ordenado que es el resultado de aplicar las dos funciones al valor.
parDeFns :: (Ord a , Num a)  => (a -> b) -> (a -> c) -> a -> ( b , c )
parDeFns funcion1 funcion2 valor = (funcion1 valor ,  funcion2 valor)

--Orden Superior + LISTAS

--1 Definir la función esMultiploDeAlguno/2, que recibe un número y una lista y devuelve True si el número es múltiplo de alguno de los números de la lista. 
esMultiploDeAlguno :: Int -> [Int] -> Bool
esMultiploDeAlguno numero lista = any (condicionMultiplo numero) lista

condicionMultiplo :: Int -> Int -> Bool
condicionMultiplo numero = (==0) . (numero `mod`)

--2 Armar una función promedios/1, que dada una lista de listas me devuelve la lista de los promedios de cada lista-elemento. Implementar una solución utilizando map/2. 
    -- [[8,6],[7,9,4],[6,2,4],[9,6]] ------------->[7,6.67,4,7.5] 

promedios :: [[Int]] -> [Float] --
promedios listaDeListas = map promedioLista listaDeListas

-- map :: (a->b) -> [a] -> [b]  aplica una operacion a una lista

--le paso una condicion y una lista y de esa lista extrae lo que tiene esa condicion
promedioLista :: [Int] -> Float
promedioLista lista = fromIntegral (sum lista) / fromIntegral (length lista)

--3 Armar una función promediosSinAplazos que dada una lista de listas me devuelve la lista de los promedios de cada lista-elemento, excluyendo los que sean menores a 4 que no se cuentan.
--Implementar una solución utilizando map/2. 

promediosSinAplazos :: [[Int]] -> [Float]
promediosSinAplazos listaDeListas = map promedioListaSinAplazos listaDeListas

promedioListaSinAplazos :: [Int] -> Float
promedioListaSinAplazos lista = fromIntegral (sum (sinAplazos lista)) / fromIntegral (length (sinAplazos lista))

sinAplazos :: [Int] -> [Int]
sinAplazos = filter (>= 4)

--4 Definir la función mejoresNotas, que dada la información de un curso devuelve la lista con la mejor nota de cada alumno. Utilizar la función predefinida maximum/1
mejoresNotas :: [[Int]] -> [Int]
mejoresNotas curso = map maximum curso 

--maximum [a]-> a

--5 Definir la función aprobó/1, que dada la lista de las notas de un alumno devuelve True si el alumno aprobó. Se dice que un alumno aprobó si todas sus notas son 6 o más.
--Utilizar la función predefinida minimum/1. 
--Si minimum < 6 entonces False
aprobo :: [Int] -> Bool
aprobo alumno = minimum alumno >= 6

--6 Definir la función aprobaron/1, que dada la información de un curso devuelve la información de los alumnos que aprobaron. usar la función aprobó
aprobaron :: [[Int]] -> [[Int]]
aprobaron curso = filter aprobo curso

--7 Definir la función divisores/1, que recibe un número y devuelve la lista de divisores. para calcular divisores n alcanza con revisar los números entre 1 y n. 
divisores :: Int -> [Int]
divisores numero = filter (condicionDivisor numero )[1 .. numero]

--filter :: (a->Bool) -> [a] -> [a]
condicionDivisor :: Int -> Int -> Bool
condicionDivisor numero divisor = numero `mod` divisor == 0

--Explicacion completa de la funcion divisores:
-- [1 .. numero] crea una lista que va desde el 1 hasta el numero
-- filter filtra de esa lista una lista que cumpla la condicionDivisor
--condicionDivisor devuelve una funcion QUE ESPERA UN PARAMETRO. ESE PARAMETRO ES UNO DE LA LISTA [1 .. numero]. Si la funcion da TRUE LO DEJA. Si da FALSE lo saca. 

--8 Definir la función exists/2, que dadas una función booleana y una lista devuelve True si la función da True para algún elemento de la lista
exists :: (a->Bool) -> [a] -> Bool
exists condicion lista = any condicion lista

--9 Definir la función hayAlgunNegativo/2, que dada una lista de números y un (…algo…) devuelve True si hay algún nro. negativo
--no estoy segura sobre la consigna en realidad
hayAlgunNegativo :: (Ord a , Num a) => [a] -> b -> Bool
hayAlgunNegativo numeros _ = any (<0) numeros

--10 Definir la función aplicarFunciones/2, que dadas una lista de funciones y un valor cualquiera, devuelve la lista del resultado de aplicar las funciones al valor.
aplicarFunciones ::  [a->b] -> a -> [b]
aplicarFunciones listaDeFunciones valor = map ($ valor) listaDeFunciones 

--11 Definir la función sumaF/2, que dadas una lista de funciones y un número, devuelve la suma del resultado de aplicar las funciones al número.
sumaF :: (Ord a, Num a ) => [a -> a] -> a -> a
sumaF listaDeFunciones numero = sum . aplicarFunciones listaDeFunciones $ numero

--12 En un momento le llega la información sobre la habilidad de cada jugador de un equipo, que es un número entre 0 y 12, y la orden de subir la forma de todos los jugadores en un número entero
--Ahora, ningún jugador puede tener más de 12 de habilidad; si un jugador tiene 11 y la orden es subir 2, pasa a 12, no a 13; si estaba en 12 se queda en 12.

subirHabilidad :: Int -> [Int] -> [Int]
subirHabilidad sumar habilidades = map sumo habilidades --ahora solo falta que si tiene 11 solo sume 1 y si tiene 12 lo deje asi

sumo :: Int -> Int
sumo habilidad
    | habilidad == 12 = habilidad
    | habilidad == 11 = habilidad + 1
    | otherwise = habilidad + 2 

--13 Ahora el requerimiento es más genérico: hay que cambiar la habilidad de cada jugador según una función que recibe la vieja habilidad y devuelve la nueva.
--Armar: una función flimitada que recibe una función f y un número n, y devuelve f n garantizando que quede entre 0 y 12 (si f n < 0 debe devolver 0, si f n > 12 debe devolver 12).

flimitada :: (Int -> Int) -> Int -> Int
flimitada funcion habilidad = max (min (funcion habilidad) 12) 0 

--a Definir una función cambiarHabilidad/2, que reciba una función f y una lista de habilidades, y devuelva el resultado de aplicar f con las garantías de rango que da flimitada

cambiarHabilidad :: (Int -> Int ) -> [Int] -> [Int]
cambiarHabilidad funcion habilidades = (map . flimitada) funcion habilidades

--b Usar cambiarHabilidad/2 para llevar a 4 a los que tenían menos de 4, dejando como estaban al resto.
--cambiarHabilidad (max 4) [2,4,5,3,8]

--15 Usar takeWhile/2 para definir las siguientes funciones:
--a primerosPares/1, que recibe una lista de números y devuelve la sublista hasta el primer no par exclusive
primerosPares :: [Int] -> [Int]
primerosPares listaDeNumeros = takeWhile even listaDeNumeros

--b primerosDivisores/2, que recibe una lista de números y un número n, y devuelve la sublista hasta el primer número que no es divisor de n exclusive.
primerosDivisores :: Int -> [Int] -> [Int]
primerosDivisores n listaDeNumeros= takeWhile (divisible n) listaDeNumeros

divisible :: Int -> Int -> Bool
divisible n numero= mod n numero == 0

--c primerosNoDivisores/2, que recibe una lista de números y un número n, y devuelve la sublista hasta el primer número que sí es divisor de n exclusive. 

primerosNoDivisores :: Int -> [Int] -> [Int]
primerosNoDivisores n listaDeNumeros= takeWhile (not . divisible n) listaDeNumeros

--16 Se representa la información sobre ingresos y egresos de una persona en cada mes de un año mediante dos listas, de 12 elementos cada una.
--Definir la función: huboMesMejorDe/3, que dadas las listas de ingresos y egresos y un número, devuelve True si el resultado de algún mes es mayor que el número. 


huboMesMejorDe :: [Int] -> [Int] -> Int -> Bool
huboMesMejorDe ingresos egresos numero = any (>numero) (map sumarParesDeTuplas $ zip ingresos egresos)
--huboMesMejorDe ingresos egresos numero = any (>numero) (map (sumarParesDeTuplas) (zip ingresos egresos)) 

sumarParesDeTuplas :: (Int,Int) -> Int
sumarParesDeTuplas (numero1, numero2) = numero1 + (- numero2 )

--17
--a Definir la función crecimientoAnual/1,que recibe como parámetro la edad de la persona, y devuelve cuánto tiene que crecer en un año. 
--Hacerlo con guardas. La fórmula para 1 a 10 años es 24 - (edad * 2).

crecimientoAnual :: Int -> Int
crecimientoAnual edad 
    | edad >= 1 && edad <= 10 = 24 - (edad *2)
    | edad <= 15 = 4
    | edad <= 17 = 2
    | edad <= 19 = 1
    | otherwise = 0

--b Definir la función crecimientoEntreEdades/2, que recibe como parámetros dos edades y devuelve cuánto tiene que crecer una persona entre esas dos edades
--Definir la función crecimientoEntreEdades en una sola línea, usando map y suma.

crecimientoEntreEdades :: Int -> Int -> Int
crecimientoEntreEdades edad1 edad2 = sum . map crecimientoAnual $ [edad1 .. edad2 + (-1)] 

--c Armar una función alturasEnUnAnio/2, que dada una edad y una lista de alturas de personas, devuelva la altura de esas personas un año después.

alturasEnUnAnio :: Int -> [Int] -> [Int]
alturasEnUnAnio edad alturas = map (+ crecimientoAnual edad) alturas

--d Definir la función alturaEnEdades/3, que recibe la altura y la edad de una persona y una lista de edades, y devuelve la lista de la altura que va a tener esa persona en cada una de las edades

alturaEnEdades :: Int -> Int -> [Int] -> [Int]
alturaEnEdades altura edad listaDeEdades = map (+ altura) (map (crecimientoEntreEdades edad) listaDeEdades)

--18 Se tiene información de las lluvias en un determinado mes 
--a Definir la función rachasLluvia/1, que devuelve una lista de las listas de los días seguidos que llovió.
rachasLluvia :: [Int] -> [[Int]]
rachasLluvia lluviasDelMes
    | null lluviasDelMes= []
    | all (==0) lluviasDelMes = []
    | otherwise = [takeWhile (>0) (resto lluviasDelMes)] ++ rachasLluvia (dropWhile (>0) (resto lluviasDelMes))
    
resto :: [Int] -> [Int]
resto = dropWhile (==0)

--b A partir de esta definir mayorRachaDeLluvias/1, que devuelve la cantidad máxima de días seguidos que llovió.
mayorRachaDeLluvias :: [[Int]] -> Int
mayorRachaDeLluvias rachasDeLluvias
    | null rachasDeLluvias = 0
    | otherwise = maximum (map length rachasDeLluvias)

--19 Definir una función que sume una lista de números. Nota: Resolverlo utilizando foldl/foldr. 
sumarListaDeNumeros :: Num a => [a] -> a
sumarListaDeNumeros lista = foldl (+) 0 lista

--20 Definir una función que resuelva la productoria de una lista de números. Nota: Resolverlo utilizando foldl/foldr.
productoriaDeUnaLista :: Num a => [a] -> a
productoriaDeUnaLista listaDeNumeros = foldl (*) 1 listaDeNumeros

--21 Definir la función dispersion, que recibe una lista de números y devuelve la dispersión de los valores, o sea máximo - mínimo. Nota: Probar de utilizar foldr.
dispersionDeUnaLista :: (Ord a , Num a) => [a] -> a
dispersionDeUnaLista [] = 0
dispersionDeUnaLista listaDeNumeros = foldr (max) (head listaDeNumeros) listaDeNumeros - foldr (min) (head listaDeNumeros) listaDeNumeros


