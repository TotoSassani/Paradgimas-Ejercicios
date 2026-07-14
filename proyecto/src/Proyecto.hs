{-# OPTIONS_GHC -Wno-missing-fields #-}
module Proyecto where
import PdePreludat
import Data.List (isPrefixOf, isSuffixOf)
import Data.Functor.Contravariant (comparisonEquivalence)
import Data.List (maximumBy)
import Data.Function (on)

--Funciones Auxiliares
mismoPersonaje :: Personaje -> Personaje -> Bool --tenemos funcion personajesIguales pero esa no compara el nombre de los personajes
mismoPersonaje p1 p2 = nombre p1 == nombre p2 && inteligencia p1 == inteligencia p2 && vagancia p1 == vagancia p2 && map titulo (movimiento p1) == map titulo (movimiento p2)

compararComplejidad :: String -> String -> Bool
compararComplejidad complejidadActual complejidadEsperada = complejidadActual == complejidadEsperada

contieneString :: String -> String -> Bool 
contieneString palabraContenida palabraCompleta = palabraContenida `isSuffixOf` palabraCompleta

agregarStringANombre :: String -> String -> String
agregarStringANombre original palabraAgregar = original ++ palabraAgregar

agregarALista :: Movimiento -> [Movimiento] -> [Movimiento]
agregarALista mov listaMov  = mov : listaMov

modificarVaganciaInteligencia :: Number -> Number -> Number
modificarVaganciaInteligencia valorActual valorParaModificar = valorActual + valorParaModificar

modificarVagancia :: Number -> Personaje -> Personaje
modificarVagancia valorParaModificar personaje = personaje {vagancia = max 0 (vagancia personaje + valorParaModificar)} -- pasar arriba

modificarNombre :: String -> Personaje -> Personaje
modificarNombre stringAgregar personaje = personaje {nombre = agregarStringANombre (nombre personaje) stringAgregar } -- pasar arriba

modificarMovimiento :: Movimiento -> Personaje -> Personaje
modificarMovimiento movimientoAgregar personaje = personaje {movimiento = agregarALista movimientoAgregar (movimiento personaje)} -- pasar arriba

modificarInteligenciaPorPorcentaje :: Number -> Personaje -> Personaje
modificarInteligenciaPorPorcentaje porcentaje personaje = personaje{inteligencia = inteligencia personaje + (inteligencia personaje * porcentaje) / 100} -- pasar arriba

--EJERCICIO 1

data Personaje = Personaje {
    nombre :: String,
    inteligencia :: Number,
    vagancia :: Number,
    movimiento :: [Movimiento],
    powerUp :: [PowerUps]
} deriving Show
instance Eq Personaje where p1 == p2 = nombre p1 == nombre p2 && inteligencia p1 == inteligencia p2 && vagancia p1 == vagancia p2 && map titulo (movimiento p1) == map titulo (movimiento p2)

data Movimiento = Movimiento {
    titulo :: String,
   complejidad :: String,
    eficaz :: Bool
} deriving (Eq, Show)


type Mision = Personaje -> Bool

type PowerUps = Personaje -> Personaje

mordecai :: Personaje
mordecai = Personaje "Mordecai" 90 60 [extrahuevordinarioMordecai] [videoJuegos, taeKwonMortal movimientoBloqueo, picante]
movimientoBloqueo = Movimiento "Bloqueo" "media" True


extrahuevordinarioMordecai :: Movimiento
extrahuevordinarioMordecai = Movimiento "Extrahuevordinario" "media" True


rigby :: Personaje
rigby = Personaje "Rigby" 55 101 [] [cafeCafe 200, taeKwonMortal movimientoGolpe]

movimientoGolpe = Movimiento "Golpe" "baja" False

eileen :: Personaje 
eileen = Personaje "Eileen" 120 0 [espiritosoEileen,saltoMortalEileen] []

espiritosoEileen :: Movimiento 
espiritosoEileen = Movimiento "Espiritoso" "alta" True

saltoMortalEileen :: Movimiento
saltoMortalEileen = Movimiento "Salto Mortal" "alta" True

cj :: Personaje
cj = mordecai {nombre = "Cj" , movimiento = [extrahuevordinarioCj]}

extrahuevordinarioCj :: Movimiento
extrahuevordinarioCj = Movimiento "Extrahuevordinario" "alta" True

fantabuloso :: Movimiento 
fantabuloso = Movimiento "Fantabuloso" "alta" False

moriones :: Movimiento
moriones = Movimiento "Moriones" "baja" True

maestroDeLosVideojuegos :: Movimiento
maestroDeLosVideojuegos = Movimiento "Maestro de los videojuegos" "alta" True

--EJERCICIO 2

esCool :: Movimiento -> Bool
esCool movimiento =  compararComplejidad (complejidad movimiento) "alta"  && eficaz movimiento

esMortal :: Movimiento -> Bool
esMortal (Movimiento titulo _ _) = contieneString "Mortal" titulo

esGlamoroso :: Movimiento -> Bool
esGlamoroso (Movimiento titulo complejidad eficaz) = esCool (Movimiento titulo complejidad eficaz) && contieneString "oso" titulo 

esFlojo :: Movimiento -> Bool
esFlojo movimiento = not(eficaz movimiento) || compararComplejidad (complejidad movimiento) "baja"

puedeAprenderlo :: Personaje -> Movimiento-> Bool
puedeAprenderlo (Personaje _ inteligencia _ _ _ ) (Movimiento _ "alta" _) = inteligencia >= 90
puedeAprenderlo (Personaje _ inteligencia _ _ _) (Movimiento _ "media" _) = inteligencia >= 60 
puedeAprenderlo personaje movimiento = inteligencia personaje >= inteligenciaNecesaria (complejidad movimiento) 


inteligenciaNecesaria :: String -> Number
inteligenciaNecesaria "alta" = 90
inteligenciaNecesaria "media" = 60
inteligenciaNecesaria "baja" = 0


--EJERCICIO 3

fiestaLosMartes :: PowerUps
fiestaLosMartes  = modificarNombre " Bullicio" . modificarVagancia (-10) 
   


taeKwonMortal :: Movimiento -> PowerUps
taeKwonMortal mov personaje
    | puedeAprenderlo personaje mov = modificarMovimiento nuevoMovimiento personaje 
    |otherwise = personaje 
    where nuevoMovimiento = Movimiento (agregarStringANombre (titulo mov) " mortal") (complejidad mov) (eficaz mov)





menteMax :: String -> PowerUps
menteMax complejidad personaje
    |puedeAprenderlo personaje movimientoMoriones = modificarInteligenciaPorPorcentaje 10 . modificarMovimiento movimientoMoriones $ personaje
    |otherwise = modificarInteligenciaPorPorcentaje 10 personaje
    where movimientoMoriones = (Movimiento "Moriones" complejidad False)

videoJuegos ::PowerUps 
videoJuegos personaje
    |puedeAprenderlo personaje maestroDeLosVideojuegos = modificarInteligenciaPorPorcentaje 5 . modificarVagancia 35 . modificarMovimiento maestroDeLosVideojuegos $ personaje 
    |otherwise = personaje

type CafeIngerido = Number 

cafeCafe :: CafeIngerido -> PowerUps 
cafeCafe cantCafe  = modificarInteligenciaPorPorcentaje (cantCafe / 200) . modificarVagancia (-100) 
    
porcentajeSegunCafe :: CafeIngerido -> Number 
porcentajeSegunCafe cantCafe = (cantCafe / 200) * 0.01 

picante :: Personaje -> Personaje 
picante = id 


--EJERCICIO 4


puedeRealizarMision :: Mision -> Personaje -> Bool
puedeRealizarMision mision personaje  = tieneMovimientos personaje && mision personaje

tieneMovimientos :: Mision
tieneMovimientos personaje = movimiento personaje /= []

desafioExtrahuevordinario :: Mision
desafioExtrahuevordinario personaje = any cumpleDesafioExtraHuevordinario (movimiento personaje) 

cumpleDesafioExtraHuevordinario :: Movimiento -> Bool
cumpleDesafioExtraHuevordinario movimiento = (titulo movimiento) == "Extrahuevordinario" && compararComplejidad (complejidad movimiento )"alta" || compararComplejidad (complejidad movimiento) "media" && eficaz movimiento

darCarinio :: Mision
darCarinio personaje = nombre personaje  /= "Rigby"

esVago:: Personaje -> Bool
esVago personaje = (vagancia personaje) >= 70

beberMississipiQueen :: Mision
beberMississipiQueen personaje = (nombre personaje == "Mordecai" || nombre personaje == "Benson" || nombre personaje == "Rigby") && not(esVago personaje)

cambiarFocoDeLuz ::  Mision
cambiarFocoDeLuz personaje = not(beberMississipiQueen personaje)

-- =======================Parte 2=======================
--EJERCICIO 2

versionSuprema :: Personaje -> Personaje
versionSuprema  pers = foldl (aplicarPowerUp) pers (powerUp pers)

aplicarPowerUp :: Personaje -> PowerUps -> Personaje
aplicarPowerUp pers pup = pup pers

personajesIguales :: Personaje -> Personaje -> Bool
personajesIguales p1 p2 = inteligencia p1 == inteligencia p2 && vagancia p1 == vagancia p2 && length (movimiento p1) == length (movimiento p2)

esChad :: Personaje -> Bool
esChad personaje = personajesIguales (versionSuprema personaje) personaje


-- EJERCICIO 3
puedenCumplirMision :: Mision-> [Personaje] ->[String]
puedenCumplirMision  mision = map nombre . filter (puedeRealizarMision mision)  

vaganciaTotal :: [Personaje] -> Number
vaganciaTotal = sum . map vagancia . filter personajeFlojo  

personajeFlojo :: Personaje -> Bool
personajeFlojo personaje = any esFlojo (movimiento personaje)

nombreEficazUltraSuperCombinado :: [Personaje] -> String
nombreEficazUltraSuperCombinado  = concat . map titulo . filter filtrarEficaces . concat . map movimiento 

filtrarEficaces :: Movimiento -> Bool
filtrarEficaces movimiento = eficaz movimiento 

sinRepetidos :: Eq a => [a] -> [a]
sinRepetidos [] = []
sinRepetidos (x:xs)
    | elem x xs = sinRepetidos xs
    | otherwise = x : sinRepetidos xs

fusionPersonajes :: Personaje -> Personaje -> Personaje
fusionPersonajes p1 p2 = Personaje {nombre = nombre p1 ++ nombre p2, inteligencia = max (inteligencia p1) (inteligencia p2), vagancia = vagancia p1 + vagancia p2, movimiento = [Movimiento (nombreEficazUltraSuperCombinado [p1, p2]) "alta" True], powerUp = []}

fusionTotal :: [Personaje] -> Personaje
fusionTotal = foldl1 fusionPersonajes 

-- EJERCICIO 4

misionesSeguidasConRec :: [Mision] -> Personaje -> Number
misionesSeguidasConRec [] _ = 0
misionesSeguidasConRec (mision:misiones) personaje
    |puedeRealizarMision mision (versionSuprema personaje) = 1 + misionesSeguidasConRec misiones personaje
    |otherwise = 0

misionesSeguidasSinRec :: [Mision] -> Personaje -> Number
misionesSeguidasSinRec misiones personaje =
    fst (foldl contar (0, True) misiones)
    where
        contar (cantidad, seguir) mision
            | not seguir = (cantidad, False)
            | puedeRealizarMision mision (versionSuprema personaje) =(cantidad + 1, True)
            | otherwise = (cantidad, False)

-- en la funcion sin recursividad, el foldl va a recorrer toda la lista pero no va a aumentar el valor de cantidad porque ya la funcion contar lo bloqueo cuando el segundo elemento de la tupla se transforma en False
-- en la funcion con recursividad, va a cortar cuando encuentre alguna mision que no pueda realizar


-- EJERCICIO 5

cuantosAumentan :: Personaje -> [PowerUps] -> (Personaje -> Number) -> Number 
cuantosAumentan pj powerUps caracteristica = length . filter (modificaCaracteristica pj caracteristica) $ powerUps
 
modificaCaracteristica :: Personaje -> (Personaje -> Number) -> PowerUps-> Bool 
modificaCaracteristica pj caracteristica pu = caracteristica (pu pj) > caracteristica pj

personajeMasPotenciado :: [Personaje] -> Personaje
personajeMasPotenciado =
    maximumBy (compare `on` personajeConPowerUpsMasUtiles)

--personajeMasPotenciado :: [Personaje] -> Personaje
--personajeMasPotenciado = foldl1 comparar

personajeConPowerUpsMasUtiles :: Personaje -> Number
personajeConPowerUpsMasUtiles personaje = cuantosAumentan personaje (powerUp personaje) cantMovimientosComplejidadAlta

cantMovimientosComplejidadAlta :: Personaje -> Number 
cantMovimientosComplejidadAlta personaje = length(filter complejidadAlta (movimiento personaje))

-- comparar :: Personaje -> Personaje -> Personaje
-- comparar p1 p2 
--     |personajeConPowerUpsMasUtiles p1 > personajeConPowerUpsMasUtiles p2 = p1
--     |otherwise = p2

complejidadAlta :: Movimiento -> Bool
complejidadAlta mov = complejidad mov == "alta"






