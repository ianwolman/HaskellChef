module Library where
import PdePreludat

doble :: Number -> Number
doble numero = numero + numero

--Parte A

data Participante = UnParticipante{
    nombre :: Nombre,
    trucosDeCocina :: [TrucosDeCocina],
    platoEspecialidad :: Plato
}deriving (Show)

type Nombre = String

data Plato = UnPlato{
    dificultad :: Dificultad,
    componentes :: [Componente]
}deriving (Show, Eq)

type Dificultad = Number

type Componente = (Ingrediente, Peso)

type Ingrediente = String

type Peso = Number

type TrucosDeCocina = Plato -> Plato 

agregarComponente :: Componente -> Plato -> Plato
agregarComponente unComponente unPlato = unPlato{componentes = unComponente : componentes unPlato}

endulzar :: Number -> TrucosDeCocina
endulzar unosGramosDeAzucar unPlato = agregarComponente ("Azucar", unosGramosDeAzucar) unPlato

salar :: Number -> TrucosDeCocina
salar unosGramosDeSal unPlato = agregarComponente ("Sal", unosGramosDeSal) unPlato

darSabor :: Number -> Number -> TrucosDeCocina
darSabor unosGramosDeSal unosGramosDeAzucar unPlato = (agregarComponente ("Sal", unosGramosDeSal)).(agregarComponente ("Azucar", unosGramosDeAzucar)) $ unPlato

duplicarPorcion :: TrucosDeCocina
duplicarPorcion  unPlato = unPlato{componentes = map duplicarPeso (componentes unPlato)}

duplicarPeso :: Componente -> Componente
duplicarPeso (ingrediente, unPeso) = (ingrediente, unPeso*2)

simplificar :: TrucosDeCocina
simplificar unPlato
 |masDeXComponentes 5 unPlato && masDeXDificultad 7 unPlato = (quitarComponentesMenosXGramos 10).(modificarDificultad 5) $ unPlato
 |otherwise = unPlato

quitarComponentesMenosXGramos :: Number -> Plato -> Plato
quitarComponentesMenosXGramos unosGramos unPlato = unPlato{componentes = filter (esMenosXGramos unosGramos ) (componentes unPlato)}

esMenosXGramos :: Number -> Componente -> Bool
esMenosXGramos unosGramos (_, unPeso) = unosGramos > unPeso

modificarDificultad :: Number -> Plato -> Plato
modificarDificultad unaDificultad unPlato = unPlato{dificultad = unaDificultad}

masDeXComponentes :: Number -> Plato -> Bool
masDeXComponentes unaCantidad unPlato = length(componentes unPlato) > unaCantidad

masDeXDificultad :: Number -> Plato -> Bool
masDeXDificultad unaDificultad unPlato = (dificultad unPlato) > unaDificultad

tieneXAlimento :: Ingrediente -> Plato -> Bool
tieneXAlimento unIngrediente unPlato = any (\(ingrediente,_) -> ingrediente == unIngrediente) (componentes unPlato)

esVegano :: Plato -> Bool
esVegano unPlato = not (tieneXAlimento "Carne" unPlato) && not (tieneXAlimento "Huevos" unPlato) && not (tieneXAlimento "Alimentos Lacteos" unPlato)

esSinTacc :: Plato -> Bool
esSinTacc unPlato = not (tieneXAlimento "Harina" unPlato)

esComplejo :: Plato -> Bool
esComplejo unPlato = masDeXComponentes 5 unPlato && masDeXDificultad 7 unPlato

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = any (\(ingrediente, peso) -> ingrediente == "Sal" && peso > 2) (componentes unPlato)

--Parte B


pepeRonccino = UnParticipante{
    nombre = "Pepe Ronccino",
    trucosDeCocina = [darSabor 2 5, duplicarPorcion, simplificar],
    platoEspecialidad = UnPlato{
        dificultad = 9,
        componentes = [("Sal", 3), ("Carne", 230), ("Salsa", 30), ("Perejil", 5), ("Berenjena", 100), ("Aceite", 20)]
    }
}

--Parte C

cocinar :: Participante -> Plato
cocinar unParticipante = foldl (\plato truco -> truco plato) (platoEspecialidad unParticipante) (trucosDeCocina unParticipante)

esMejorQue :: Plato -> Plato -> Bool
esMejorQue unPlato otroPlato = dificultad unPlato > dificultad otroPlato && sumaDeComponentes unPlato < sumaDeComponentes otroPlato

sumaDeComponentes :: Plato -> Number
sumaDeComponentes unPlato = sum (map snd (componentes unPlato))

participanteEstrella :: [Participante] -> Participante
participanteEstrella [unParticipante] = unParticipante 
participanteEstrella (unParticipante : otroParticipante : resto)
 | esMejorQue (cocinar unParticipante) (cocinar otroParticipante) = participanteEstrella (unParticipante : resto)
 | otherwise = participanteEstrella (otroParticipante : resto)