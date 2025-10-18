{--¡Bien hecho, camaradas! ¡Otra campaña exitosa dedicada al Olimpo! Hemos de celebrar con el botín obtenido esta noche, ¡porque no sabemos si el día de mañana podremos disfrutarlo!
Nos remontamos a tiempos remotos, una época antigua, donde la línea entre hombre y Dios estaba mucho más desdibujada. Así es: nos encontramos en la Grecia antigua, los héroes y la guerra son nuestra moneda corriente, y la sangre y los gritos comparten mesa con nosotros. 
Todo héroe tiene un nombre, pero por lo general nos referimos a ellos por su epíteto. Sin embargo, hay muchos héroes que no conocemos. Esto se debe a que todo héroe tiene un reconocimiento y aquellos con uno bajo no han logrado pasar a la historia, aunque agradecemos eternamente su coraje ante la adversidad. Para ayudarse en sus pesares del día a día, los héroes llevan consigo diversos artefactos, que tienen una rareza, indicativos de lo valiosos que son.
Modelar a los héroes. Tip: lean todo el enunciado!
Hacer que un héroe pase a la historia. Esto varía según el índice de reconocimiento que tenga el héroe a la hora de su muerte:
Si su reconocimiento es mayor a 1000, su epíteto pasa a ser "El mítico", y no obtiene ningún artefacto. ¿Qué artefacto podría desear tal espécimen?
Si tiene un reconocimiento de al menos 500, su epíteto pasa a ser "El magnífico" y añade a sus artefactos la lanza del Olimpo (100 de rareza). 
Si tiene menos de 500, pero más de 100, su epíteto pasa a ser "Hoplita" y añade a sus artefactos una Xiphos (50 de rareza).
En cualquier otro caso, no pasa a la historia, es decir, no gana ningún epíteto o artefacto.
Día a día, los héroes realizan tareas. Llamamos tareas a algo que modifica a un héroe de alguna manera, algo tan variado como aumentar su reconocimiento, obtener un nuevo epíteto o artefacto, y muchas más. Tras realizar una tarea, los héroes se la anotan en una lista, para luego recordarlas y presumirlas ante sus compañeros. Hay infinidad de tareas que un héroe puede realizar, por el momento conocemos las siguientes:
Encontrar un artefacto: el héroe gana tanto reconocimiento como rareza del artefacto, además de guardarlo entre los que lleva.
Escalar el Olimpo: esta ardua tarea recompensa a quien la realice otorgándole 500 unidades de reconocimiento y triplica la rareza de todos sus artefactos, pero desecha todos aquellos que luego de triplicar su rareza no tengan un mínimo de 1000 unidades. Además, obtiene "El relámpago de Zeus" (un artefacto de 500 unidades de rareza).
Ayudar a cruzar la calle: incluso en la antigua Grecia los adultos mayores necesitan ayuda para ello. Los héroes que realicen esta tarea obtiene el epíteto "Groso", donde la última 'o' se repite tantas veces como cuadras haya ayudado a cruzar. Por ejemplo, ayudar a cruzar una cuadra es simplemente "Groso", pero ayudar a cruzar 5 cuadras es "Grosooooo".
Matar una bestia: Cada bestia tiene una debilidad (por ejemplo: que el héroe tenga cierto artefacto, o que su reconocimiento sea al menos de tanto). Si el héroe puede aprovechar esta debilidad, entonces obtiene el epíteto de "El asesino de <la bestia>". Caso contrario, huye despavorido, perdiendo su primer artefacto. Además, tal cobardía es recompensada con el epíteto  "El cobarde".
Modelar las tareas descritas, contemplando que en el futuro podría haber más.
Modelar a Heracles, cuyo epíteto es "Guardián del Olimpo" y tiene un reconocimiento de 700. Lleva una pistola de 1000 unidades de rareza (es un fierro en la antigua Grecia, obviamente que es raro) y el relámpago de Zeus. Este Heracles es el Heracles antes de realizar sus doce tareas, hasta ahora sabemos que solo hizo una tarea...
Modelar la tarea "matar al león de Nemea", que es una bestia cuya debilidad es que el epíteto del héroe sea de 20 caracteres o más. Esta es la tarea que realizó Heracles.
Hacer que un héroe haga una tarea. Esto nos devuelve un nuevo héroe con todos los cambios que conlleva realizar una tarea.
Hacer que dos héroes presuman sus logros ante el otro. Como resultado, queremos conocer la tupla que tenga en primer lugar al ganador de la contienda, y en segundo al perdedor. Cuando dos héroes presumen, comparan de la siguiente manera:
Si un héroe tiene más reconocimiento que el otro, entonces es el ganador.
Si tienen el mismo reconocimiento, pero la sumatoria de las rarezas de los artefactos de un héroe es mayor al otro, entonces es el ganador.
Caso contrario, ambos realizan todas las tareas del otro, y vuelven a hacer la comparación desde el principio. Llegado a este punto, el intercambio se hace tantas veces sea necesario hasta que haya un ganador.
¿Cuál es el resultado de hacer que presuman dos héroes con reconocimiento 100, ningún artefacto y ninguna tarea realizada?
Obviamente, los Dioses no se quedan cruzados de brazos. Al contrario, son ellos quienes imparten terribles misiones ante nuestros héroes. Claro es el ejemplo de Heracles con sus doce tareas, o bien conocidas bajo el nombre de labores. Llamamos labor a un conjunto de tareas que un héroe realiza secuencialmente.
Hacer que un héroe realice una labor, obteniendo como resultado el héroe tras haber realizado todas las tareas.
Si invocamos la función anterior con una labor infinita, ¿se podrá conocer el estado final del héroe? ¿Por qué?
--}

--1
data Heroe = Heroe{
    epiteto :: String,
    reconocimiento :: Float,
    artefactos :: [Artefacto],
    tareas :: [Tarea]  
}

type Artefacto = (String,Float) --tmb lo podría haber hecho un data

--2
pasarALaHistoria :: Heroe -> Heroe
pasarALaHistoria heroe 
    | reconocimiento heroe > 1000 = cambiarEpiteto "El mítico" heroe 
    | reconocimiento heroe > 500 = cambiarEpiteto "El magnífico" . aniadirArtefacto ("lanza",100) $ heroe
    | reconocimiento heroe > 100 = cambiarEpiteto "Hoplita" . aniadirArtefacto ("xiphos",50) $ heroe
    | otherwise = heroe

cambiarEpiteto :: String -> Heroe -> Heroe
cambiarEpiteto nuevoEpiteto heroe = heroe {epiteto= nuevoEpiteto}

aniadirArtefacto :: Artefacto -> Heroe -> Heroe
aniadirArtefacto nuevoArtefacto heroe = heroe{artefactos= nuevoArtefacto : artefactos heroe }  --si no necesito que queden en orden nuevoArtefacto : artefactos heroe

--cambiarArtefacto :: 

--3
type Tarea = Heroe -> Heroe

encontrarUnArtefacto :: Artefacto -> Tarea
encontrarUnArtefacto artefacto = sumarReconocimiento (snd artefacto) . aniadirArtefacto artefacto

sumarReconocimiento :: Float -> Heroe -> Heroe
sumarReconocimiento sumar heroe= heroe{reconocimiento= reconocimiento heroe + sumar}

escalarElOlimpo :: Tarea
escalarElOlimpo = sumarReconocimiento 500 . multiplicarRarezasPorTresYFiltrar . aniadirArtefacto relampagoDeZeuz --no hay que aniadir tarea pq eso lo hago en realizar tarea

relampagoDeZeuz :: Artefacto
relampagoDeZeuz = ("relampago de Zeuz" , 500) 

aniadirTarea :: Tarea -> Heroe -> Heroe
aniadirTarea nuevaTarea heroe = heroe{tareas= tareas heroe ++ [nuevaTarea]}  --podria ser mejor : si no importa el orden

--ESTO ME COSTO UN POCO BASTANTE
multiplicarRarezasPorTresYFiltrar :: Heroe -> Heroe
multiplicarRarezasPorTresYFiltrar heroe = heroe {artefactos = filter ((>= 1000) . snd) $ map triplicarRarezas (artefactos heroe)}  

triplicarRarezas :: Artefacto -> Artefacto
triplicarRarezas (nombreArtefacto,rareza) =  (nombreArtefacto, rareza * 3)

ayudarCruzar :: Int -> Tarea
ayudarCruzar cantVeces = cambiarEpiteto (queTanGroso cantVeces). aniadirTarea (ayudarCruzar cantVeces)

queTanGroso :: Int -> String        --replicate o iterate
queTanGroso cantVeces
    | cantVeces == 1 = "Groso"
    | otherwise = queTanGroso (cantVeces-1) ++ "o"

data Bestia = Bestia{
    nombre :: String,
    debilidad :: Heroe->Bool
}

matarUnaBestia :: Bestia -> Tarea
matarUnaBestia bestia heroe
    | debilidad bestia heroe= cambiarEpiteto ("El asesino de " ++ nombre bestia ) . aniadirTarea (matarUnaBestia bestia) $ heroe
    | otherwise = cambiarEpiteto "El cobarde" . aniadirTarea (matarUnaBestia bestia) $ heroe  --deberia ponerle la tarea?

--4
heracles :: Heroe
heracles = Heroe "Guardian del Olimpo" 700 [("pistola",1000),("relampago de Zeuz",500)] [matarUnaBestia leonDeNemea] 

--5 COSTO PERO CREO QUE SE LOGRO
leonDeNemea :: Bestia
leonDeNemea = Bestia "Leon de nemea" (\heroe -> length (epiteto heroe) >20 )  --otra forma ((> 20) . length . epiteto)

--6 IMPORTANTISIMO PQ SIEMPRE ME CONFUNDI
hacerUnaTarea :: Tarea -> Heroe -> Heroe
hacerUnaTarea nuevaTarea heroe = aniadirTarea nuevaTarea (nuevaTarea heroe)  --nuevaTarea heroe es como f(heroe) y una vez que ya hice eso agrego la nuevaTarea a este nuevo heroe. 

--7 
presumirLogros :: Heroe -> Heroe -> (Heroe, Heroe)  
presumirLogros heroe1 heroe2 
    | reconocimiento heroe1 > reconocimiento heroe2 = (heroe1, heroe2)
    | reconocimiento heroe2 > reconocimiento heroe1 = (heroe2, heroe1)
    | sumaRarezas heroe1 > sumaRarezas heroe2       = (heroe1, heroe2)
    | sumaRarezas heroe2 > sumaRarezas heroe1       = (heroe2, heroe1)
    | otherwise = presumirLogros (hacerTareasDelOtro heroe1 heroe2) (hacerTareasDelOtro heroe2 heroe1)

sumaRarezas :: Heroe -> Float
sumaRarezas = sum . map snd . artefactos

--REVISAR PQ ME ENCANTA
hacerTareasDelOtro :: Heroe -> Heroe -> Heroe
hacerTareasDelOtro heroe contrincante = foldl (flip hacerUnaTarea) heroe (tareas contrincante)

--8 ¿Cuál es el resultado de hacer que presuman dos héroes con reconocimiento 100, ningún artefacto y ninguna tarea realizada?
--Se queda en un bucle infinito

--9 Hacer que un héroe realice una labor, obteniendo como resultado el héroe tras haber realizado todas las tareas. (Llamamos labor a un conjunto de tareas que un héroe realiza secuencialmente.)
realizarUnaLabor :: [Tarea] -> Heroe -> Heroe
realizarUnaLabor nuevasTareas heroe = foldr hacerUnaTarea heroe nuevasTareas  

--10 Si invocamos la función anterior con una labor infinita, ¿se podrá conocer el estado final del héroe? ¿Por qué?
--No, no se puede conocer el estado final del héroe si se invoca realizarUnaLabor con una labor infinita. Esto se debe a que la función está implementada utilizando foldr, que aplica las tareas de forma recursiva desde la derecha. Si bien foldr puede operar sobre listas infinitas en ciertos casos gracias a la evaluación perezosa (lazy evaluation) de Haskell, en este caso particular, cada tarea debe ser aplicada completamente sobre el héroe para obtener el resultado final. Dado que la lista de tareas es infinita, no se llega nunca a una condición de corte que permita iniciar la aplicación de las tareas. Por lo tanto, la evaluación no termina y el resultado final del héroe nunca se puede obtener.
--foldr puede trabajar con listas infinitas, pero solo cuando el resultado puede producirse de manera perezosa (lazy). En este caso, el resultado depende de aplicar todas las tareas, por lo que una labor infinita no termina nunca.
--Lazy evaluation: evalua uno a uno!