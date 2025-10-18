{-# OPTIONS_GHC -Wno-name-shadowing #-}
import Text.Show.Functions

data Auto = Auto {
    velocidadMaxima :: Float,
    estabilidad     :: Float,
    tuneos          :: [Tuneo],
    nitro           :: Auto -> Auto
} deriving (Show)

type Tuneo = (String, Float)

--1
esRapido :: Auto -> Bool
esRapido auto = (>150) . velocidadMaxima $ auto

--2
tieneFacha :: Auto -> Bool
tieneFacha auto = tiene "luces de neon" auto && tiene "carroceria deportiva" auto

tiene :: String -> Auto-> Bool
tiene tuneo auto = elem tuneo . map fst . tuneos $ auto

--3
puedeCompetir :: Auto -> Bool
puedeCompetir auto = (>1000) . sum . map snd . tuneos $ auto

--4
tunear :: [Tuneo] -> Auto -> Auto
tunear nuevosTuneos auto = auto{tuneos= tuneos auto ++ nuevosTuneos} 

--nitro:: Auto-Auto
--5 
type Nitro = Auto -> Auto

nx :: Nitro
nx auto = multiplicadorDeVelocidad 2 auto

multiplicadorDeVelocidad :: Float -> Auto -> Auto
multiplicadorDeVelocidad multiplicador auto = auto{velocidadMaxima = velocidadMaxima auto * multiplicador }

--6
nos:: Float -> Nitro
nos litros auto = modificarEstabilidad ((-) litros) . multiplicadorDeVelocidad litros $ auto  --todo esto tiene que volver algo de tipo auto

modificarEstabilidad :: (Float -> Float) -> Auto -> Auto 
modificarEstabilidad modificador auto = auto{estabilidad= modificador. estabilidad $ auto}

--7 nitroRacing: probablemente usado por Brian en la primera película, si el auto no tiene aeroventilas, este nitro quita todos los tuneos del auto, deja la estabilidad en 0 y disminuye la velocidad en un 10%; sin embargo, si posee aeroventilas, reduce la estabilidad en un 25% y agrega un tuneo gratuito llamado “Paracaídas” (porque claramente hay que frenar el auto, ¿o no?).

nitroRacing :: Nitro 
nitroRacing auto 
    |  tiene "aeroventilas" auto = multiplicadorDeVelocidad (0.9) . modificarEstabilidad (const 0) $ auto {tuneos=[]}  
    | otherwise = tunear [("Paracaidas",0)] . modificarEstabilidad (*0.75) $ auto

--8 modelar autos
autoDeHector :: Auto
autoDeHector = Auto 120 100 [("altas shantas",0)] nx

autoDeToreto :: Auto
autoDeToreto = Auto 250 200 [("aeroventilas",15000)] id    --no se si esta bien

autoDeBrian :: Auto
autoDeBrian = Auto 200 40 [("luces de neon",30000),("turbo",40000), ("aire acondicionado",10000)] (nitroRacing . nos 10) 

--9
data Conductor = Conductor {
    nombre :: String,
    auto :: Auto,
    formaDeConducirlo :: Auto -> Auto
} deriving (Show)

--a
brian :: Conductor
brian= Conductor "Brian" autoDeBrian id

--usarElNitroQueTiene :: Auto -> Auto
--usarElNitroQueTiene auto = auto;

--b
toreto :: Conductor
toreto= Conductor "Toreto" autoDeToreto (multiplicadorDeVelocidad 2 . modificarEstabilidad (*100))

--c
hector :: Conductor
hector = Conductor "Hector" autoDeHector (tunear [("caracoles",0)])

--10
conducirSuAuto :: Conductor -> Auto 
conducirSuAuto conductor = formaDeConducirlo conductor (auto conductor)               

--11
handicap :: Auto -> Float
handicap auto = velocidadMaxima auto * estabilidad auto / fromIntegral (length (tuneos auto))

--12
sortBy _ [] = []
sortBy f (x:xs) = 
    sortBy f menores ++ [x] ++ sortBy f mayores
    where
    menorSegun e = f e < f x
    menores = filter menorSegun xs
    mayores = filter (not . menorSegun) xs

--12

correrUnaPicada :: [Conductor] -> [String]
correrUnaPicada = (map nombre). (sortBy handicapPiloto). conducir .(filter puedeCompetir . auto) $ Conductor

conducir :: Conductor -> Conductor
conducir unConductor = unConductor {auto= conducirSuAuto unConductor}

handicapPiloto :: Conductor -> Float
handicapPiloto conductor = handicap . auto $ conductor

--13
conducirColaborativamente :: [Conductor] -> Auto -> Auto
conducirColaborativamente unosConductores unAuto = foldr (conducirCualquierAuto unAuto) unosConductores

conducirCualquierAuto :: Auto -> Conductor -> Auto
conducirCualquierAuto unAuto unConductor = formaDeConducirlo unConductor $ unAuto



--ultimo punto
noImportaPorCuantoGanarEsGanar :: (t -> t -> t) -> (Conductor -> t) -> [Conductor] -> t
noImportaPorCuantoGanarEsGanar x w = foldr1 (\n m -> x n m) . map w . filter ((>=200).velocidadMaxima.auto)

--filter:: (a->Bool) -> [a] -> [a]
--map :: (a->b) ->[a] -> [b]
--foldr1 :: (a->a->a) -> [a] -> a

--filter tiene que recibir algo de tipo [a] y devuelve algo de tipo [a]    
-- map recibe w que tiene que ser (a->b) y  algo de tipo [a] y devuelve algo de tipo [b]
--foldr1 recibe una funcion lambda de tipo (b->b->b) y recibe lo que devolvio map que es de tipo [b] para devolver algo de tipo b

--filter ((>=200).velocidadMaxima.auto) :: [a] -> [a]
-- map w :: [a] ->[b]
--foldr1 (\n m -> x n m) :: [b] -> b


--w es de tipo (a->b)
--x es de tippo (b->b->b)
-- ademas la funcion recibe un parametro explicito que es de tipo [a]    -->es re obvio pq esta simplificado
--la funcion devuekve algo de tipo b

--quedaria noImportaPorCuantoGanarEsGanar :: (b->b->b) -> (a->b) -> [a] -> b