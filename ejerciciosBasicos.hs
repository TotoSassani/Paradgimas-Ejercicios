-- module EjerciciosBasicos where
-- import PdePreludat

-- sumar a b = a+ b

-- 1) Definir la función esMultiploDeTres/1, que devuelve True si un número es múltiplo de 3 
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Eta reduce" #-}
multiploTres :: Int -> Bool
multiploTres numero =  mod numero 3 == 0

-- 2) Definir la función esMultiploDe/2, que devuelve True si el segundo es múltiplo del primero
esMultiploDe :: Int -> Int -> Bool
esMultiploDe numero otroNumero = mod otroNumero numero == 0

-- 3) Definir la función cubo/1, devuelve el cubo de un número.
cuboNumero :: Int -> Int
cuboNumero numero = numero^3  --- b*b*b tambien es otra opcion.Applicative.

--4) Definir la función area/2, devuelve el área de un rectángulo a partir de su base y su altura.
area :: Int -> Int -> Int
area base altura = base * altura

--5) Definir la función esBisiesto/1, indica si un año es bisiesto. (Un año es bisiesto si es divisible por 400 o es divisible por 4 pero no es divisible por 100) Nota: Resolverlo reutilizando la función esMultiploDe/2
esBisiesto :: Int -> Bool
esBisiesto anio = esMultiploDe 400 anio|| (esMultiploDe 4 anio && not (esMultiploDe 100 anio))

--6) Definir la función celsiusToFahr/1, pasa una temperatura en grados Celsius a grados Fahrenheit
celsiusToFahr :: Float -> Float
celsiusToFahr tempCelsius = (tempCelsius * 1.8) + 32

--7) Definir la función fahrToCelsius/1, la inversa de la anterior.
fahrToCelsius :: Float -> Float
fahrToCelsius tempFahrenheit = (tempFahrenheit - 32) * 5/9
-- fahrTocelsius tempFahrenheit = (tempFahrenheit - 32) / 1.8

--8) Definir la función haceFrioF/1, indica si una temperatura expresada en grados Fahrenheit es fría. Decimos que hace frío si la temperatura es menor a 8 grados Celsius.
haceFrioF :: Float -> Bool
haceFrioF temperatura = fahrToCelsius temperatura < 8

--9) Definir la función mcm/2 que devuelva el mínimo común múltiplo entre dos números, de acuerdo a esta fórmula. m.c.m.(a, b) = {a * b} / {m.c.d.(a, b)} 
mcm :: Int -> Int -> Int
mcm unNumero otroNumero  = div (unNumero * otroNumero)  (gcd unNumero otroNumero)

--10) Trabajamos con tres números que imaginamos como el nivel del río Paraná a la altura de Corrientes medido en tres días consecutivos; cada medición es un entero que representa una cantidad de cm. 
-- P.ej. medí los días 1, 2 y 3, las mediciones son: 322 cm, 283 cm, y 294 cm. 
-- A partir de estos tres números, podemos obtener algunas conclusiones. 

medicion1 :: Float
medicion1 = 322
medicion2 :: Float
medicion2 = 283
medicion3 :: Float
medicion3 = 294

-- a) dispersion, que toma los tres valores y devuelve la diferencia entre el más alto y el más bajo. Ayuda: extender max y min a tres argumentos, usando las versiones de dos elementos. 
--De esa forma se puede definir dispersión sin escribir ninguna guarda (las guardas están en max y min, que estamos usando).
maximaMedicion :: Float -> Float -> Float -> Float
maximaMedicion medicion1 medicion2 medicion3 = max medicion3 (max medicion1 medicion2)

minimaMedicion :: Float -> Float -> Float -> Float
minimaMedicion medicion1 medicion2 medicion3 = min medicion3 (min medicion1 medicion2)

dispersion :: Float -> Float -> Float -> Float
dispersion medicion1 medicion2 medicion3 = maximaMedicion medicion1 medicion2 medicion3  - minimaMedicion medicion1 medicion2 medicion3

--b) diasParejos, diasLocos y diasNormales reciben los valores de los tres días. Se dice que son días parejos si la dispersión es chica, que son días locos si la dispersión es grande, y que son días normales si no son ni parejos ni locos. Una dispersión se considera chica si es de menos de 30 cm, y grande si es de más de un metro. 
--Nota: Definir diasNormales a partir de las otras dos, no volver a hacer las cuentas. 

diasParejos :: Float -> Float -> Float -> Bool
diasParejos medicion1 medicion2 medicion3 = dispersion medicion1 medicion2 medicion3 < 30

diasLocos :: Float -> Float -> Float -> Bool
diasLocos medicion1 medicion2 medicion3 = dispersion medicion1 medicion2 medicion3 > 100

diasNormales :: Float -> Float -> Float -> Bool
diasNormales medicion1 medicion2 medicion3 = not(diasLocos medicion1 medicion2 medicion3) && not(diasParejos medicion1 medicion2 medicion3)

--11)En una plantación de pinos, de cada árbol se conoce la altura expresada en cm. El peso de un pino se puede calcular a partir de la altura así: 3 kg x cm hasta 3 metros, 2 kg x cm arriba de los 3 metros. P.ej. 2 metros ⇒  600 kg, 5 metros ⇒  1300 kg. 
-- Los pinos se usan para llevarlos a una fábrica de muebles, a la que le sirven árboles de entre 400 y 1000 kilos, un pino fuera de este rango no le sirve a la fábrica. Para esta situación: 
-- Definir la función pesoPino, recibe la altura de un pino y devuelve su peso. 
-- Definir la función esPesoUtil, recibe un peso en kg y devuelve True si un pino de ese peso le sirve a la fábrica, y False en caso contrario. 
-- Definir la función sirvePino, recibe la altura de un pino y devuelve True si un pino de ese peso le sirve a la fábrica, y False en caso contrario. Usar composición en la definición. 

-- 1 metro son 100 cm

-- 3 kg x cm hasta 3 metros
-- 2 kg x cm arriba de los 3 metros
-- Los pinos se usan para llevarlos a una fábrica de muebles, a la que le sirven árboles de entre 400 y 1000 kilos, un pino fuera de este rango no le sirve a la fábrica

pasajeCm :: Int -> Int
pasajeCm metro = metro * 100

pesoPinos :: Int -> Int                        
pesoPinos altura 
    |pasajeCm altura <= 300 = 3 * pasajeCm altura 
    |otherwise = 300 * 3 + (pasajeCm altura - 300) * 2

--Definir la función esPesoUtil, recibe un peso en kg y devuelve True si un pino de ese peso le sirve a la fábrica, y False en caso contrario. 
-- a la que le sirven árboles de entre 400 y 1000 kilos

esPesoUtil :: Int -> Bool
esPesoUtil peso = peso >= 400 && peso <= 1000

---Definir la función sirvePino, recibe la altura de un pino y devuelve True si un pino de ese peso le sirve a la fábrica, y False en caso contrario. Usar composición en la definición. 

sirvePino :: Int -> Bool
sirvePino altura = esPesoUtil . pesoPinos $ altura 
--OTRA MANERA ::: sirvePino altura = esPesoUtil(pesoPinos altura)



