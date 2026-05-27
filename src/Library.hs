module Library where
import PdePreludat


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
