--PRIMERA PARTE
--1
data Persona = Persona {
    edad :: Int,
    items :: [String],
    experiencia :: Int
} deriving (Show,Eq)

data Criatura = Criatura {
    peligrosidad :: Int,
    debilidad :: Persona -> Bool
}

siempreDetras :: Criatura
siempreDetras = Criatura 0 (const False)  --no hay nada que se pueda hacer

gnomos :: Int -> Criatura
gnomos cantidad = Criatura  (2 ^ cantidad) tieneSoplador

tieneSoplador :: Persona -> Bool
tieneSoplador = elem "soplador" . items

fantasma :: Int -> (Persona -> Bool) -> Criatura
fantasma poder = Criatura (poder * 20)

--2
enfrentarCriatura :: Criatura -> Persona -> Persona
enfrentarCriatura unaCriatura unaPersona
    | debilidad unaCriatura unaPersona = sumarExperiencia (peligrosidad unaCriatura)  unaPersona
    | otherwise= sumarExperiencia 1 unaPersona

sumarExperiencia :: Int -> Persona -> Persona
sumarExperiencia incremento persona = persona {experiencia = experiencia persona + incremento}

--3 	
--a
experienciaPorEnfrentrarCriaturas :: [Criatura] -> Persona -> Int
experienciaPorEnfrentrarCriaturas criaturas unaPersona = experiencia (enfrentar criaturas unaPersona) - experiencia unaPersona

enfrentar :: [Criatura] -> Persona -> Persona
enfrentar criaturas unaPersona = foldr enfrentarCriatura unaPersona criaturas

--b 
criaturasEjemplo :: [Criatura]
criaturasEjemplo = [siempreDetras, gnomos 10, fantasma 3 (\persona -> edad persona <13 && elem "disfraz de oveja" (items persona)), fantasma 1 (\persona -> experiencia persona > 10) ]

--SEGUNDA PARTE
--1
zipWithIf :: (a -> b -> b) -> (b -> Bool) -> [a] -> [b] -> [b]
zipWithIf _ _ [] _ = []
zipWithIf _ _ _ [] = []
zipWithIf funcion1 funcion2 (x1:xs1) (x2: xs2)
    | funcion2 x2 = x2 : zipWithIf funcion1 funcion2 (x1:xs1) xs2
    | otherwise =  funcion1 x1 x2 : zipWithIf funcion1 funcion2 xs1 xs2

--2)
cesar :: Char -> String -> String
cesar letraClave = zipWithIf desencriptarLetra esLetra (repeat letraClave)

abecedarioDesde :: Char -> [Char]
abecedarioDesde letra = [letra .. 'z'] ++ takeWhile (/= letra) ['a'..'z']

desencriptarLetra :: Char -> Char -> Char
desencriptarLetra letraClave letraADesencriptar = (!!) ['a' .. 'z'] (length (takeWhile (/= letraADesencriptar) (abecedarioDesde letraClave)))

esLetra :: Char -> Bool
esLetra letra = letra `elem` ['a' .. 'z']