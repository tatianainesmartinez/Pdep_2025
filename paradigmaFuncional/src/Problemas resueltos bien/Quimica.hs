{-Excelsior! ¡Encontramos la manera de convertir la tierra en oro mágicamente! O eso creían los alquimistas, aunque en realidad no era magia, si no que era ciencia, química para ser exactos.
Hoy en día, las sustancias químicas abundan. Es por ello que, para llevar un mejor recuento de las sustancias ya existentes y las nuevas creadas, nos decidimos a hacer un sistema 
con dicho fin, en Haskell.
En nuestro análisis, nos encontramos con que las sustancias pueden clasificarse en dos tipos: compuestas o sencillas. 
Las sustancias sencillas son aquellas que se corresponden directamente a un elemento de la tabla periódica, de allí su otro nombre, elemento. De los elementos conocemos su nombre, 
símbolo químico y número atómico.
Las sustancias compuestas, o simplemente compuestos, son aquellas que tienen una serie de componentes. Un componente es un par formado por una sustancia y la cantidad de moléculas de esa 
sustancia. La sustancia del componente puede ser un elemento o un compuesto. Además, los compuestos, al igual que las sustancias simples, tienen un nombre, pero no número atómico. 
También poseen un símbolo o fórmula química, la cual no nos interesa conocer en todo momento, ya que es deducible a partir de las sustancias que la componen.
Ah, nos olvidábamos, también sabemos que todas las sustancias poseen un grupo o especie, que puede ser metal, no metal, halógeno o gas noble.
Se pide, entonces
Modelar las siguientes sustancias:
El hidrógeno y el oxígeno 
El agua, sustancia compuesta por 2 hidrógenos y 1 oxígeno.
Obtener el nombre de unión de un elemento. Esto se logra añadiendo “uro” al final del nombre, pero solo si el nombre termina en consonante. Si termina en vocal, se busca hasta la última 
consonante y luego sí, se le concatena “uro”. Por ejemplo, el nombre de unión del Fluor es “fluoruro”, mientras que el nombre de unión del mercurio es “mercururo”.
Poder saber si una sustancia conduce bien según un criterio. Los criterios actuales son electricidad y calor, pero podría haber más. 
Los metales conducen bien cualquier criterio, sean 
compuestos o elementos. Los elementos que sean gases nobles conducen bien la electricidad, y 
los compuestos halógenos conducen bien el calor. 
Para el resto, no son buenos conductores.
Combinar 2 nombres. Al nombre de unión del primero lo concatenamos con el segundo, agregando un “ de “ entre medio. Por ejemplo, si combino “cloro” y “sodio” debería obtener “cloruro de sodio”.

5. Mezclar una serie de componentes entre si. El resultado de dicha mezcla será un compuesto. Sus componentes serán los componentes mezclados. El nombre se forma de combinar los nombres
de la sustancia de cada componenete. La especie sera, arbitrariamente, un no metal.

6.Obtener la fórmula de una sustancia:
-para los elementos es su símbolo químico
-para los compuestos es la concatenación de las representaciones de sus componentes y se pone entre paréntesis
La representación de un componente depende de la cantidad de moléculas:
si tiene una, entonces solo es la fórmula de su sustancia
si tiene más, entonces es la fórmula de su sustancia y la cantidad
Por ejemplo, la fórmula del agua debería ser (H2O). ¡Recuerden que una sustancia compuesta puede estar compuesta por otras sustancias compuestas! -}

data Sustancia 
    = Elemento String String Int Grupo 
    | Compuesto String [(Sustancia, Int)]
    deriving (Show,Eq)

data Grupo
    = Metal 
    | NoMetal
    | Halogeno
    | GasNoble
    deriving (Show,Eq)

hidrogeno :: Sustancia
hidrogeno = Elemento "Hidrogeno" "H" 1 NoMetal 
oxigeno :: Sustancia
oxigeno = Elemento "Oxigeno" "O" 8 NoMetal
agua :: Sustancia
agua = Compuesto "Agua" [(hidrogeno, 2) , (oxigeno, 1)]

cloro :: Sustancia
cloro = Elemento "Cloro" "Cl" 17 Halogeno

nombreDeUnion :: Sustancia -> String
nombreDeUnion elemento = (reverse . dropWhile vocal . reverse $ nombre elemento) ++ "uro"

nombre :: Sustancia -> String
nombre (Elemento nomEl _ _ _ ) = nomEl

vocal :: Char -> Bool
vocal 'a' = True
vocal 'e' = True
vocal 'i' = True
vocal 'o' = True
vocal 'u' = True
vocal _ = False 

conductorDeCalor :: Sustancia -> Bool  --Este es para elementos
conductorDeCalor (Elemento _ _ _ Metal) = True --Metal va sin "" pq en data Grupo declaramos Metal asi tal cual sin ""
conductorDeCalor (Elemento _ _ _ _) = False
conductorDeCalor (Compuesto _ elementosDelCompuesto) = any (esHalogenoOMetal . fst) elementosDelCompuesto

esHalogenoOMetal :: Sustancia -> Bool
esHalogenoOMetal (Elemento _ _ _ Metal) = True
esHalogenoOMetal (Elemento _ _ _ Halogeno) = True
esHalogenoOMetal _= False

conductorDeElectricidad :: Sustancia -> Bool
conductorDeElectricidad (Elemento _ _ _ Metal) = True
conductorDeElectricidad (Elemento _ _ _ GasNoble) = True
conductorDeElectricidad (Elemento _ _ _ _) = False
conductorDeElectricidad (Compuesto _ elementosDelCompuesto) = any (esMetal . fst) elementosDelCompuesto  ---revisar esto q no m acuero pq

esMetal ::Sustancia -> Bool
esMetal (Elemento _ _ _ Metal) = True
esMetal _ = False

combinarDosNombres :: Sustancia -> Sustancia -> String
combinarDosNombres sustancia1 sustancia2 = nombreDeUnion sustancia1 ++ " de " ++ nombreDeUnion sustancia2

--5 no se si se m hubiera ocurrido mezclarComponentes
mezclarComponentes :: [(Sustancia, Int)] -> Sustancia 
mezclarComponentes componentes = Compuesto (concat (map (obtenerNombre . fst) componentes)) componentes

obtenerNombre :: Sustancia -> String
obtenerNombre (Elemento nomEl _ _ _ ) = nomEl
obtenerNombre (Compuesto nombre _) = nombre

--6
formula :: Sustancia -> String
formula (Elemento _ simbolo _ _) = simbolo
formula (Compuesto _ elementosDelCompuesto) = simboloYNumero elementosDelCompuesto

simboloYNumero :: [(Sustancia, Int)] -> String
simboloYNumero elementos = concat (map datosNecesarios elementos)

obtenerSimboloQuimico :: Sustancia -> String
obtenerSimboloQuimico (Elemento _ simbolo _ _) = simbolo

datosNecesarios :: (Sustancia, Int) -> String
datosNecesarios (sustancia, cantidad) = obtenerSimboloQuimico sustancia ++ mostrarCantidad cantidad

mostrarCantidad :: Int -> String
mostrarCantidad 1 = ""
mostrarCantidad n = show n