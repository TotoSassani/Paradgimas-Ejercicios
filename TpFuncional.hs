--              "nombre" inteligencia vagancia movimientos  
type Personaje = (String, Int, Int, [Movimientos])   
                --  titulo  complejidad eficaz
type Movimientos = (String, String, Bool)

mordecai :: Personaje
mordecai = ("mordecai", 90, 60, [extrahuevordinarioMordecai]) 

rigby :: Personaje
rigby = ("rigby", 55, 101, [])

eileen :: Personaje
eileen = ("Eileen", 120, 0, [espiritosoEileen, saltoMortalEileen])

cj :: Personaje
cj = ("Cj", 90, 60, [extrahuevordinarioCj])

extrahuevordinarioMordecai :: Movimientos
extrahuevordinarioMordecai = ("Extrahuevordinario", "media", True)  

espiritosoEileen :: Movimientos
espiritosoEileen = ("Espiritoso", "alta", True)

saltoMortalEileen :: Movimientos
saltoMortalEileen = ("Salto Mortal", "alta", True)

extrahuevordinarioCj :: Movimientos
extrahuevordinarioCj = ("Extrahuevordinario", "alta", True)

esCool :: Movimientos -> Bool
esCool (_,complejidad, eficaz) = complejidad == "alta" && eficaz == True




-- esMortal :: Personaje -> Bool 
-- esMortal (titulo _ _ ) = titulo == 