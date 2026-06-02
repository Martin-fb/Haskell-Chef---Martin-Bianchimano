module Library where
import PdePreludat

doble :: Number -> Number
doble num = num*2

-- Definicion de Datas y Alias
data Plato = UnPlato{
    dificultad :: Number,
    componentes :: [Componente]
} 
type Componente = (Ingrediente, Peso)
type Ingrediente = String
type Peso = Number

type Truco = Plato -> Plato 
data Participante = UnParticipante {
    nombre :: String,
    trucosDeCocina :: [Truco],
    especialidad :: Plato
}

-- Funciones sobre campos de los Datas

agregarComponente :: [Componente] -> Plato -> Plato
agregarComponente unosComponentes unPlato = unPlato{componentes = componentes unPlato ++ unosComponentes}
modificarDificultad :: Number -> Plato -> Plato
modificarDificultad unNum unPlato = unPlato{dificultad = unNum}
duplicarCantidad :: Componente -> Componente
duplicarCantidad (unIngrediente,unaCantidad) = (unIngrediente, unaCantidad*2)

-- Parte A - Trucos

endulzar :: Componente -> Plato -> Plato
endulzar ("Azucar", unNum) unPlato = agregarComponente [("Azucar", unNum)] unPlato

salar :: Componente -> Plato -> Plato
salar ("Sal", unNum) unPlato = agregarComponente [("Sal", unNum)] unPlato

darSabor :: Number -> Number -> Plato -> Plato
darSabor unNum otroNum unPlato = agregarComponente [("Sal", unNum), ("Azucar", otroNum)] unPlato

duplicarPorcion :: Plato -> Plato
duplicarPorcion unPlato = unPlato{componentes = map duplicarCantidad (componentes unPlato)}

simplificar :: Plato -> Plato
simplificar unPlato 
    | esComplejo unPlato = quitarPoco (modificarDificultad 7 unPlato) 
    | otherwise = unPlato

quitarPoco :: Plato -> Plato
quitarPoco unPlato = unPlato {componentes = filter (\(ingrediente,cantidad) -> cantidad >= 10) (componentes unPlato)}

-- Cosas sobre los Platos


esVegano :: Plato -> Bool
esVegano unPlato = not (any (\(ingrediente,_) -> elem ingrediente ["Carne", "Huevo", "Leche", "Queso"]) (componentes unPlato))

esSinTacc :: Plato -> Bool
esSinTacc unPlato = elem "Harina" (map fst (componentes unPlato))

esComplejo :: Plato -> Bool
esComplejo unPlato = (length (componentes unPlato) > 5) && ((dificultad unPlato) > 7)

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = snd (head (filter (\(ingrediente,_) -> ingrediente == "Sal") (componentes unPlato))) > 2

-- Parte B - Modelaje de Pepe y su Plato

pepe :: Participante
pepe = UnParticipante{
    nombre = "Pepe Ronccino",
    trucosDeCocina = [darSabor 2 5, simplificar, duplicarPorcion],
    especialidad = platoPepe
}
platoPepe :: Plato
platoPepe = UnPlato{
    dificultad = 8,
    componentes = [("Sal", 5)]
}

-- Parte C - Funcionalidades del Concurso

cocinar :: Participante -> Plato
cocinar unParticipante = foldl (\plato trucos -> trucos plato) (especialidad unParticipante) (trucosDeCocina unParticipante) 

esMejorQue :: Plato -> Plato -> Bool 
esMejorQue unPlato otroPlato = (((dificultad unPlato) > (dificultad otroPlato))) && ((sum.map snd $ componentes unPlato) > (sum.map snd $ componentes otroPlato))

participanteEstrella :: [Participante] -> Participante
participanteEstrella (x:[]) = x -- Caso Base
participanteEstrella (x:xs) -- Caso Recursivo
    | esMejorQue (cocinar x) (cocinar (participanteEstrella xs)) = x
    | otherwise = participanteEstrella xs

-- Parte D - Platinum

armarComponente :: Number -> Componente 
armarComponente num = ("Ingrediente " ++ show num, num)

platinum :: Plato
platinum = UnPlato{
    dificultad = 10,
    componentes = map armarComponente [1 ..] 
}
{- ¿Qué pasa al aplicar los trucos de la parte A?
1) endulzar: Se agrega el azucar sin problemas
2) salar: Se agrega la sal sin problemas
3) darSabor: Se agregan la sal y el zazucar sin problemas
4) duplicarPorcion: Se duplica todo sin problemas
5) simplificar: Se queda comprobando el valor del length del plato infinitamente así que no avanza   

-}

{- ¿Qué pasa al hacer las preguntas de la parte A?
1) esVegano: No puede terminar de verificar si existe alguno de los ingredientes (Carne, huevo, leche o queso) asi que queda avanzando entre los componentes infinitamente
2) esSinTacc: No puede terminar de verificar si tiene harina o no así que queda avanzando entre los componentes infinitamente
3) esComplejo: Se queda comprobando el valor del length del plato infinitamente así que no avanza
4) noAptoHipertension: No puede terminar de verificar si tiene sal o no así que se queda avanzando entre los componentes infinitamente

-}

{- ¿Se puede saber si el platinum es mejor que otro plato?
Se puede saber que no es mejor a otro con la misma dificultad pero si se encuentra con otro con menor dificultad se va a quedar avanzando entre los componentes infinitamente

-}