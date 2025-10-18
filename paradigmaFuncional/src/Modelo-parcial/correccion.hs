{-# OPTIONS_GHC -Wno-missing-export-lists #-}
import Main (realizarRutina, sacado, perezoso)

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

--la mejor forma de hacerlo sin usar recursividad: ME ENCANTA
cantidadOptimaDeMinutos :: Guerrero -> Int
cantidadOptimaDeMinutos unGuerrero = head . dropWhile (estaCansado . flip descansar unGuerrero) $ [0 ..]

cantidadOptimaDeMinutos' :: Guerrero -> Int
cantidadOptimaDeMinutos' unGuerrero = length . takeWhile estaCansado . map (flip descansar unGuerrero) $ [0 ..]

-------------------------------- 4 --------------------------------
type FormaDeEntrenar = Rutina -> Rutina

type Rutina = [Ejercicio]

realizarRutina :: Rutina -> Guerrero -> Guerrero
realizarRutina unosEjercios unGuerrero = foldr realizarEjercicio unGuerrero (rutinaSegunFormaDeEntrenar unGuerrero unosEjercicios)

rutinaSegunFormaDeEntrenar :: Guerrero -> Rutina -> Rutina
rutinaSegunFormaDeEntrenar unGuerrero unaRutina = (personalidad unGuerrero) unaRutina

sacado :: FormaDeEntrenar
sacado unaRutina = unaRutina

--si es perezoso descansa 5 minutos entre cada ejercicio
perezoso :: FormaDeEntrenar
perezoso unaRutina = concatMap (: [descansar 5]) unaRutina

tramposo :: FormaDeEntrenar 
tramposo unaRutina = []


{-- data FormaDeEntrenar = Sacado | Perezoso | Tramposo

type Rutina = [Ejercicio]

realizarRutina :: Rutina -> Guerrero -> Guerrero
realizarRutina unosEjercios unGuerrero = foldr realizarEjercicio unGuerrero (rutinaSegunFormaDeEntrenar unGuerrero unosEjercicios)

rutinaSegunFormaDeEntrenar :: Guerrero -> Rutina -> Rutina
rutinaSegunFormaDeEntrenar unGuerrero unaRutina = rutinaSegun (personalidad unGuerrero) unaRutina

rutinaSegun :: Personalidad -> Rutina -> Rutina
rutinaSegun Sacado unaRutina = unaRutina
rutinaSegun Perezoso unaRutina = descansar 5. unaRutina
rutinaSegun Tramposo unaRutina = [] --}


