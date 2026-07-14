module Spec where
import PdePreludat
import Proyecto
import Test.Hspec

correrTests :: IO ()
correrTests = hspec $ do
  describe "Tests TP Funcional" $ do
    it "El movimiento espiritoso de Eileen tiene que ser cool" $ do
      esCool espiritosoEileen `shouldBe` True
    it "El movimiento extrahuevordinario de Mordecai no tiene que ser cool" $ do
      esCool extrahuevordinarioMordecai `shouldBe` False

    it "El movimiento salto mortal de Eileen tiene que ser mortal" $ do
      esMortal saltoMortalEileen `shouldBe` True
    it "El movimiento espiritoso de Eileen no tiene que ser mortal" $ do
      esMortal espiritosoEileen `shouldBe` False

    it "El movimiento espiritoso de Eileen tiene que ser glamoroso" $ do
      esGlamoroso espiritosoEileen `shouldBe` True
    it "El movimiento fantabuloso no tiene que ser glamoroso" $ do
      esGlamoroso fantabuloso `shouldBe` False
    it "El movimiento extrahuevordinario de Mordecai no tiene que ser glamoroso" $ do
      esGlamoroso extrahuevordinarioMordecai `shouldBe` False
    it "El movimiento extrahuevordinario de Cj no tiene que ser glamoroso" $ do
      esGlamoroso extrahuevordinarioCj `shouldBe` False

    it "El movimiento movimiento moriones tiene que ser flojo" $ do
      esFlojo moriones `shouldBe` True
    it "El movimiento extrahuevordinario de Cj no tiene que ser flojo" $ do
      esFlojo extrahuevordinarioCj `shouldBe` False

    it "Mordecai puede aprender el salto mortal de Eileen" $ do
      puedeAprenderlo mordecai saltoMortalEileen `shouldBe` True
    it "Rigby no puede aprender el movimiento extrahuevordinario de Mordecai" $ do
      puedeAprenderlo rigby extrahuevordinarioMordecai `shouldBe` False
    it "Rigby no puede aprender el movimiento extrahuevordinario de Mordecai" $ do
      puedeAprenderlo rigby extrahuevordinarioMordecai `shouldBe` False
    it "Rigby puede aprender el movimiento Moriones" $ do
      puedeAprenderlo rigby moriones `shouldBe` True

    it "aplicar PowerUp fiestaLosMartes a Mordecai" $ do
      fiestaLosMartes mordecai  `shouldBe` (Personaje "Mordecai Bullicio" 90 50 [extrahuevordinarioMordecai] [videoJuegos, taeKwonMortal movimientoBloqueo, picante]) --probamos con movimiento moriones que mordecai puede realizarlo
    it "aplicar el powerUp taeKwonMortal con el movimiento ExtraHuevordinario de Mordecai a Eileen" $ do
      taeKwonMortal extrahuevordinarioMordecai eileen  `shouldBe` (Personaje "Eileen" 120  0 [(Movimiento "Extrahuevordinario mortal" "media" True),espiritosoEileen,saltoMortalEileen] []) 
    it "aplicar el powerUp taeKwonMortal con el movimiento salMortal de Eileen a Rigby" $ do
      taeKwonMortal saltoMortalEileen rigby  `shouldBe` (Personaje "Rigby" 55  101 [] [cafeCafe 200, taeKwonMortal movimientoGolpe]) 
    it "aplicar el powerUp cafeCafe con 400cm3 de cafe a Eileen" $ do
      cafeCafe 400 eileen  `shouldBe` (Personaje "Eileen" 122.4   0 [espiritosoEileen,saltoMortalEileen ] []) 
    it "aplicar el powerUp menteMax con complejidad alta a Mordecai" $ do
      menteMax "alta" mordecai  `shouldBe` (Personaje "Mordecai" 99 60 [(Movimiento "Moriones" "alta" False),extrahuevordinarioMordecai] [videoJuegos, taeKwonMortal movimientoBloqueo, picante]) 
    it "aplicar el powerUp menteMax con complejidad media a Rigby" $ do
      menteMax "media" rigby  `shouldBe` (Personaje "Rigby"  60.5  101 [] [cafeCafe 200, taeKwonMortal movimientoGolpe]) 
    it "aplicar el powerUp videoJuegos a Cj" $ do
       videoJuegos cj  `shouldBe` (Personaje "Cj" 94.5 95 [maestroDeLosVideojuegos,extrahuevordinarioCj] [videoJuegos, taeKwonMortal movimientoBloqueo, picante]) 
    it "aplicar el powerUp picante a Mordecai" $ do
       picante mordecai  `shouldBe` (Personaje "Mordecai" 90 60 [extrahuevordinarioMordecai] [videoJuegos, taeKwonMortal movimientoBloqueo, picante]) 

    it "Rigby (base) no puede realizar ninguna mision" $ do
      puedeRealizarMision desafioExtrahuevordinario rigby  `shouldBe` False
    it "Rigby (base) no puede realizar ninguna mision" $ do
      puedeRealizarMision darCarinio rigby  `shouldBe` False
    it "Rigby (base) no puede realizar ninguna mision" $ do
      puedeRealizarMision beberMississipiQueen rigby  `shouldBe` False
    it "Rigby (base) no puede realizar ninguna mision" $ do
      puedeRealizarMision cambiarFocoDeLuz rigby  `shouldBe` False
    it "Rigby con el PowerUp videoJuego no puede realizar la mision darCarinio" $ do
      puedeRealizarMision darCarinio (videoJuegos rigby)  `shouldBe` False
    it "Cj puede realizar la mision darCarinio" $ do
      puedeRealizarMision darCarinio cj  `shouldBe` True
    it "Mordecai puede realizar el desafioExtraHuevordinario" $ do
      puedeRealizarMision desafioExtrahuevordinario mordecai  `shouldBe` True
    it "Cj puede realizar el desafioExtraHuevordinario" $ do
      puedeRealizarMision desafioExtrahuevordinario cj  `shouldBe` True
    it "Eileen no puede realizar el desafioExtraHuevordinario" $ do
      puedeRealizarMision desafioExtrahuevordinario eileen  `shouldBe` False
    it "Mordecai puede realizar la mision beberMississipiQueen" $ do
      puedeRealizarMision beberMississipiQueen mordecai  `shouldBe` True
    it "Cj no puede realizar la mision beberMississipiQueen" $ do
      puedeRealizarMision beberMississipiQueen cj  `shouldBe` False
    it "Rigby con el PowerUp videoJuegos no puede realizar la mision beberMississipiQueen" $ do
      puedeRealizarMision beberMississipiQueen (videoJuegos rigby)  `shouldBe` False
    it "Eileen puede realizar la mision cambiarFocoDeLuz" $ do
      puedeRealizarMision cambiarFocoDeLuz eileen  `shouldBe` True
    it "Mordecai no puede realizar la mision cambiarFocoDeLuz" $ do
      puedeRealizarMision cambiarFocoDeLuz mordecai  `shouldBe` False

    it "Al aplicarle a Rigby el cafeCafe y aprender Golpe mortal, queda con Inteligencia 55.55, Vagancia 1 y un movimiento" $ do
      versionSuprema rigby  `shouldBe` (Personaje "Rigby" 55.55 1 [Movimiento "Golpe mortal" "baja" False] [cafeCafe 200, taeKwonMortal movimientoGolpe])
    it "Cj es igual a Mordecai" $ do
      personajesIguales cj mordecai `shouldBe` True
    it "Eileen es chad" $ do
      esChad eileen `shouldBe` True
    it "Rigby no es chad" $ do
      esChad rigby `shouldBe` False

    it "Los personajes que pueden realizar la mision darCarinio" $ do
      puedenCumplirMision darCarinio [mordecai, eileen, cj, rigby] `shouldBe` ["Mordecai", "Eileen", "Cj"]
    it "Vagancia total del grupo si a Rigby se le aplica taeKwonMortal con el movimiento Golpe" $ do
      vaganciaTotal [mordecai, eileen, cj, (aplicarPowerUp rigby (taeKwonMortal movimientoGolpe))] `shouldBe` 101
    it "Movimiento eficazUltraSuperCombinado de un grupo formado por Mordecai y Eileen" $ do
      nombreEficazUltraSuperCombinado [mordecai, eileen] `shouldBe` "ExtrahuevordinarioEspiritosoSalto Mortal"
    it "Fusión de Mordecai con CJ" $ do
      fusionTotal [mordecai, cj]  `shouldBe` (Personaje "MordecaiCj" 90 120 [Movimiento "ExtrahuevordinarioExtrahuevordinario" "alta" True] [])

    it "Racha de Eileen Suprema para [darCarinio, cambiarFocoDeLuz] con recurividad" $ do
      misionesSeguidasConRec [darCarinio, cambiarFocoDeLuz] eileen `shouldBe` 2
    it "Racha de Eileen Suprema para [darCarinio, cambiarFocoDeLuz] sin recurividad" $ do
      misionesSeguidasSinRec [darCarinio, cambiarFocoDeLuz] eileen `shouldBe` 2
    it "Racha de Mordecai Supremo para [desafioExtrahuevordinario, beberMississippiQueen, darCarinio]" $ do
      misionesSeguidasSinRec [desafioExtrahuevordinario, beberMississipiQueen, darCarinio] mordecai `shouldBe` 1

    it "Mordecai con [videoJuegos, picante, menteMax alta] en base a la inteligencia" $ do
      cuantosAumentan mordecai [videoJuegos, picante, menteMax "alta"] inteligencia `shouldBe` 2
    it "Rigby con [cafeCafe 200, fiestaLosMartes] en base a la vagancia" $ do
      cuantosAumentan rigby [cafeCafe 200, fiestaLosMartes] vagancia `shouldBe` 0
    it "Cj con [videoJuegos, fiestaLosMartes] en base a la vagancia" $ do
      cuantosAumentan cj [videoJuegos, fiestaLosMartes] vagancia `shouldBe` 1
    it "Dados Mordecai, Rigby y Eileen, el personaje con powerups más útiles es Mordecai" $ do
      personajeMasPotenciado [mordecai, rigby, eileen]  `shouldBe` mordecai
    

  

    



    

    
    
    

    