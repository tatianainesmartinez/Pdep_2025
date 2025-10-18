{-# OPTIONS_GHC -Wno-missing-export-lists #-}

type FormaDeEntrenar = Ejercicio -> Guerrero -> Guerrero

data Guerrero = Guerrero{
    fatiga :: Float,
    ki :: Float,
    personalidad :: FormaDeEntrenar
}

cambiarFatiga :: (Float -> Float) -> Guerrero -> Guerrero
cambiarFatiga f unGuerrero = unGuerrero{fatiga= f . fatiga $ unGuerrero}

cambiarGains :: (Float -> Float) -> Guerrero -> Guerrero
cambiarGains f unGuerrero = unGuerrero{ki= f . ki $ unGuerrero}

type Ejercicio = Guerrero -> Guerrero

flexionesDeBrazo :: Ejercicio
flexionesDeBrazo = cambiarFatiga (+50)

saltosAlCajon :: Float -> Ejercicio
saltosAlCajon altura = cambiarGains (+ altura/10) . cambiarFatiga (+ altura/5)

snatch :: Ejercicio
snatch unGuerrero
    | esExperimentado unGuerrero = cambiarGains (*0.95) . cambiarFatiga (*0.9) $ unGuerrero
    | otherwise = cambiarFatiga (+100) unGuerrero

esExperimentado :: Guerrero -> Bool
esExperimentado = (>22000) . ki

type Estado = Guerrero -> Bool

--un guerrero esta cansado cuando la fatiga es mayor al 44% de su ki y esta exahausto cuando es mator al 72%

estaCansado :: Estado
estaCansado  = fatigaMayorA 0.44

estaExhausto :: Estado
estaExhausto = fatigaMayorA 0.72

fatigaMayorA :: Float -> Guerrero -> Bool
fatigaMayorA comparador unGuerrero = fatiga unGuerrero > comparador * ki unGuerrero

--si esta fresco, entonces simplemente  aumenta su ki y se cansa de acuerdo al ejercicio que realiza
--si esta cansado el aumento de ki se duplica y el cansancio se cuadruplica (lo que se duplica/cuadruplica  es el aumento, no el cansancio original)
--si esta exhausto no deberia estar entrenando. No aumenta su ki de ninguna manera, al contrario, su ki disminuye en un 2%

-------------------------------------1------------------------------------------------------------------

realizarEjercicio :: Ejercicio -> Guerrero -> Guerrero
realizarEjercicio unEjercio unGuerrero
    | estaExhausto unGuerrero = ajustarPorCansancio unGuerrero (unEjercio unGuerrero)
    | estaCansado unGuerrero = cambiarGains (* 0.98) unGuerrero
    | otherwise = unEjercio unGuerrero

aumentoFatiga :: Guerrero -> Guerrero -> Float                                  --lit tengo que hacer un calculo auxiliar para saber en cuanto varia la fatiga
aumentoFatiga original modificado = fatiga modificado - fatiga original

gananciaKi :: Guerrero -> Guerrero -> Float                                     --lit tengo que hacer un calculo auxiliar para saber en cuanto varia el ki
gananciaKi original modificado = ki modificado - ki original

ajustarPorCansancio :: Guerrero -> Guerrero -> Guerrero                   -- lit tengo que sumarle una vez mas el ki y 3 veces mas la fatiga
ajustarPorCansancio original modificado = cambiarGains (+ gananciaKi original modificado) (cambiarFatiga (+ (3 * aumentoFatiga original modificado)) modificado)

--------------------------------- 2 ------------------------------

descansar :: Int -> Guerrero -> Guerrero
descansar tiempo
    | tiempo <= 0 = id
    | otherwise = cambiarFatiga (sum [1..tiempo] - )

-------------------------------- 3 --------------------------------

cantidadOptimaDeMinutos'' :: Guerrero -> Int
cantidadOptimaDeMinutos'' unGuerrero
    | fatiga unGuerrero == 0 = 0
    | otherwise = 1 + (cantidadOptimaDeMinutos'' . descansar 1 $ unGuerrero)

-- otra forma de hacerlo
cantidadOptimaDeMinutos''' :: Guerrero -> Int
cantidadOptimaDeMinutos''' unGuerrero = length (takeWhile ((>= 0) . fatiga) (iterate (descansar 1) unGuerrero))

--la mejor forma de hacerlo sin usar recursividad: ME ENCANTA
cantidadOptimaDeMinutos :: Guerrero -> Int
cantidadOptimaDeMinutos unGuerrero = head . dropWhile (estaCansado . flip descansar unGuerrero) $ [0 ..]

cantidadOptimaDeMinutos' :: Guerrero -> Int
cantidadOptimaDeMinutos' unGuerrero = length . takeWhile estaCansado . map (flip descansar unGuerrero) $ [0 ..]

--Otra que esta buenisima

-- otra forma de hacerlo
--cantidadOptimaDeMinutos'' :: Guerrero -> Int
--cantidadOptimaDeMinutos'' g =
--  length (takeWhile (\n -> ((n * (n + 1)) `div` 2) ^ 2 < fatiga g) [1..])

-------------------------------- 4 ----------------------------------
--hacer que un guerrero realizce una rutina, haciendolo descansar entre cada ejercicio que hace segun la personalidad que tenga
--Los sacados hacen todos los ejercicios sin descansar en el medio
--Los perezosos descanzan 5 minutos dsp de cada ejercicio
--los tramposos no realizan ningun ejercicio

--ASI SE HACE BIEN LPM

realizarRutina :: [Ejercicio] -> Guerrero -> Guerrero
realizarRutina unaRutina unGuerrero = foldr (personalidad unGuerrero) unGuerrero unaRutina

sacado :: FormaDeEntrenar
sacado  = realizarEjercicio

perezoso :: FormaDeEntrenar
perezoso unaRutina = concatMap (: [descansar 5]) unaRutina

tramposo :: FormaDeEntrenar
tramposo unaRutina = []


{-- realizarRutina :: Guerrero -> [Ejercicio] -> Guerrero  --esta bien que personalidad sea de tipo String?
realizarRutina unGuerrero unosEjercicios
    | personalidad unGuerrero == "sacado" = foldl realizarEjercicio unGuerrero unosEjercicios
    | personalidad unGuerrero == "perezoso" = foldl (realizarEjercicio.descansar 5) unGuerrero unosEjercicios
    | otherwise = unGuerrero --}

-- Si quisieramos que un guerrero realice una rutina con ejercicios infinitos ¿se podria conocer el guerrero resultante? Justificar

{-- DEPENDE. En Haskell, aunque es un lenguaje con lazy evaluation, lo que permite trabajar con estructuras infinitas en algunos contextos, en este caso la función realizarRutina usa foldl, que necesita recorrer toda la lista para devolver un resultado. Esto es un problema cuando la lista es infinita, porque: foldl va aplicando la función desde el principio, pero no puede llegar a un resultado final sin recorrer todo. Como la lista es infinita, la evaluación nunca termina: se queda calculando indefinidamente y el programa no termina de ejecutarse. Sin embargo, si el guerrero es tramposo, entonces no se usa fold y gracias a la lazy evaluation podriamos obtener el guerrero resultante --}