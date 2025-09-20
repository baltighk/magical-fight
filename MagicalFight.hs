import Data.List (partition) -- partition hasznalatahoz ki ne töröld (formationFic)
import Data.Maybe (fromMaybe)

showState a = show a
showMage a = show a
eqMage a b =  a == b
showUnit a = show a
showOneVOne a = show a 

type Name = String
type Health = Integer
type Spell = (Integer -> Integer)
type Army = [Unit]
type EnemyArmy = Army
type Amount = Integer


data State a = Alive a | Dead
    deriving (Eq)

instance Show a => Show (State a) where
    show (Alive a) = show a
    show Dead = "Dead"

data Entity = Golem Health | HaskellElemental Health
    deriving (Eq)

instance Show Entity where
    show (Golem health) = "Golem " ++ show health
    show (HaskellElemental health) = "HaskellElemental " ++ show health

data Mage = Master Name Health Spell

instance Show Mage where
    show (Master name health _) = if health < 5 then "Wounded " ++ name else name

spell :: Mage -> Spell
spell (Master _ _ spell) = spell

health :: Mage -> Health
health (Master _ health _) = health



papi = let 
    tunderpor enemyhealth
        | enemyhealth < 8 = 0
        | even enemyhealth = div (enemyhealth * 3) 4
        | otherwise = enemyhealth - 3
    in Master "Papi" 126 tunderpor
java = Master "Java" 100 (\dmgAmount ->  dmgAmount - (mod dmgAmount 9))
traktor = Master "Traktor" 20 (\dmgAmount -> div (dmgAmount + 10) ((mod dmgAmount 4) + 1))
jani = Master "Jani" 100 (\dmgAmount -> dmgAmount - div dmgAmount 4)
skver = Master "Skver" 100 (\dmgAmount -> div (dmgAmount+4) 2)
potionMaster = 
  let pldmgAmount dmgAmount
        | dmgAmount > 85  = dmgAmount - pldmgAmount (div dmgAmount 2)
        | dmgAmount == 60 = 31
        | dmgAmount >= 51 = 1 + mod dmgAmount 30
        | otherwise = dmgAmount - 7 
  in Master "PotionMaster" 170 pldmgAmount


data Unit = M (State Mage) | E (State Entity)


instance Eq Unit where
    (M state1) == (M state2) = state1 == state2
    (E state1) == (E state2) = state1 == state2
    _ == _ = False

instance Eq Mage where
    (Master name1 health1 _) == (Master name2 health2 _) =
        name1 == name2 && health1 == health2

instance Show Unit where
    show (M state) = show state
    show (E state) = show state


formationFix :: Army -> Army
formationFix units = elo ++ halott
    where
        (elo, halott) = partition formationHelper units --partition elemeket összehasonlítja feltétel alapján helyezi az igazakat előre és a hamisakat hátra


formationHelper :: Unit -> Bool
formationHelper unit = case unit of
    M (Alive _) -> True
    E (Alive _) -> True
    _ -> False


over :: Army -> Bool
over army = all overHelper army -- overHelper függvény alkalmazva az összes armyra

overHelper :: Unit -> Bool
overHelper unit = case unit of
    E Dead -> True
    M Dead -> True
    _ -> False

fightHelper :: Integer -> Unit -> Unit
fightHelper damage unit = case unit of
    E Dead -> E Dead
    M Dead -> M Dead
    E (Alive (Golem health))
        | (health - damage) <= 0 -> E Dead
        | otherwise -> E (Alive (Golem (health - damage)))
    E (Alive (HaskellElemental health))
        | (health - damage) <= 0 -> E Dead
        | otherwise -> E (Alive (HaskellElemental (health - damage)))
    M (Alive (Master name health oldSpell))
        | (health - damage) <= 0 -> M Dead
        | otherwise -> M (Alive (Master name (health - damage) oldSpell))


fight :: EnemyArmy -> Army -> Army
fight [] allies = allies
fight _ [] = []
fight [enemy] allies
    | show enemy == "Dead" = allies
fight allies [enemy]
    | show enemy == "Dead" = [enemy]
fight (allies:alliesRest) (enemy:enemyRest)
    | show allies == "Dead" = enemy : fight alliesRest enemyRest
fight ((E (Alive (Golem health))):ellensegRest) (allies:alliesRest) =
    (fightHelper 1 allies) : fight ellensegRest alliesRest
fight ((E (Alive (HaskellElemental health))) : ellensegRest) (allies:alliesRest) =
    (fightHelper 3 allies) : fight ellensegRest alliesRest
fight ((M (Alive (Master name health spell))):ellensegRest) (allies:alliesRest) =
    (take 1 (updateUnit spell (allies:alliesRest))) ++ (fight ellensegRest (drop 1 (updateUnit spell (allies:alliesRest))))

updateUnit :: Spell -> Army -> Army
updateUnit _ [] = []
updateUnit spell (unit:rest)
    | show unit == "Dead" = unit : updateUnit spell rest
updateUnit spell ((E Dead):rest) = (E Dead) : updateUnit spell rest
updateUnit spell ((M Dead):rest) = (M Dead) : updateUnit spell rest
updateUnit spell ((E (Alive (Golem health))):rest) =
    (fightHelper 0 (E (Alive (Golem (spell health))))) : updateUnit spell rest
updateUnit spell ((E (Alive (HaskellElemental health))):rest) =
    (fightHelper 0 (E (Alive (HaskellElemental (spell health))))) : updateUnit spell rest
updateUnit spell ((M (Alive (Master name health oldSpell))):rest) =
    (fightHelper 0 (M (Alive (Master name (spell health) oldSpell)))) : updateUnit spell rest



multiHeal:: Health -> Army -> Army
multiHeal _ [] = []
--multiHeal [] _  = []
multiHeal health (M Dead : alliesRest) = 
    (M Dead) : multiHeal health alliesRest
multiHeal health ( E Dead : alliesRest) = 
    (E Dead) : multiHeal health alliesRest
multiHeal health (allies : alliesRest)
    | health > 0 = multiHeal (addHeal health (allies:alliesRest)) (multiHealHelper health (allies:alliesRest))
    | otherwise = multiHealHelper health (allies : alliesRest)

multiHealHelper :: Health -> Army -> Army
multiHealHelper health [] = []
multiHealHelper health (unit : alliesRest) = case unit of
    M Dead -> M Dead : multiHealHelper health alliesRest
    E Dead -> E Dead : multiHealHelper health alliesRest
    M (Alive (Master name health2 spell))
        | health > 0 -> M (Alive (Master name (health2 + 1) spell)) : multiHealHelper (health - 1) alliesRest
        | otherwise -> M (Alive (Master name health2 spell)) : alliesRest
    E (Alive (HaskellElemental health2))
        | health > 0 -> E (Alive (HaskellElemental (health2 + 1))) : multiHealHelper (health - 1) alliesRest
        | otherwise -> E (Alive (HaskellElemental health2)) : alliesRest
    E (Alive (Golem health2))
        | health > 0 -> E (Alive (Golem (health2 + 1))) : multiHealHelper (health - 1) alliesRest
        | otherwise -> E (Alive (Golem health2)) : alliesRest


addHeal :: Health -> Army -> Health
addHeal 0 _ = 0
addHeal health [] = health
addHeal health ((M (Alive (Master name health2 spell))) : alliesRest) = addHeal (health - 1) alliesRest
addHeal health ((E (Alive ( HaskellElemental health2 ))) : alliesRest) = addHeal (health - 1) alliesRest
addHeal health ((E (Alive (Golem health2))) : alliesRest) = addHeal (health - 1) alliesRest

addHeal health (M Dead : alliesRest) = addHeal health alliesRest
addHeal health (E Dead : alliesRest) = addHeal health alliesRest



haskellBlast :: Army -> Army
haskellBlast [] = []
haskellBlast ((E Dead):xs) = (E Dead) : (haskellBlast xs)
haskellBlast ((M Dead):xs) = (M Dead) : (haskellBlast xs)
haskellBlast (x:xs) = (take ((fromInteger(haskellBlastPlace 1 1 (x:xs)))) (x:xs)) ++ [(haskellBlastUnit 5 x) | x <- (drop (fromInteger(haskellBlastPlace 1 1 (x:xs))) ((take (fromInteger(haskellBlastPlace 1 1 (x:xs))+5))  (x:xs)))]  ++ (drop (fromInteger(haskellBlastPlace 1 1 (x:xs))+5) (x:xs))
--Pozit ugrik ha elso 5 nem jo HaskelBlastPlace segítségével


haskellBlastUnit :: Integer -> Unit -> Unit
haskellBlastUnit _ (E Dead) = E Dead
haskellBlastUnit _ (M Dead) = M Dead
haskellBlastUnit x unit = case unit of
    E (Alive (Golem health))
        | (health - x) <= 0 -> E Dead
        | otherwise -> E (Alive (Golem (health - x)))
    E (Alive (HaskellElemental health))
        | (health - x) <= 0 -> E Dead
        | otherwise -> E (Alive (HaskellElemental (health - x)))
    M (Alive (Master name health spell))
        | (health - x) <= 0 -> M Dead
        | otherwise -> M (Alive (Master name (health - x) spell))


haskellBlastAdd :: Army -> Integer
haskellBlastAdd [] = 0
haskellBlastAdd (unit:unitRest) = case unit of
    E Dead -> haskellBlastAdd unitRest
    M Dead -> haskellBlastAdd unitRest
    E (Alive (Golem health)) ->
        if health > 5
            then 5 + haskellBlastAdd unitRest
            else health + haskellBlastAdd unitRest
    E (Alive (HaskellElemental health)) ->
        if health > 5
            then 5 + haskellBlastAdd unitRest
            else health + haskellBlastAdd unitRest
    M (Alive (Master _ health _)) ->
        if health > 5
            then 5 + haskellBlastAdd unitRest
            else health + haskellBlastAdd unitRest


haskellBlastPlace :: Integer -> Integer -> Army -> Integer
haskellBlastPlace place num [] = num-1
haskellBlastPlace place num (x:xs)
    | haskellBlastAdd (take 5 (x:xs)) >= haskellBlastAdd (take 5 (xs)) = haskellBlastPlace (place+1) (num) xs
    | otherwise = haskellBlastPlace (place+1) (place+1) xs


battle :: Army -> EnemyArmy -> Maybe Army
battle [] [] = Nothing
battle [] enemies = Just enemies
battle allies [] = Just allies
battle allies enemies
    | over (allies) && over (enemies) = Nothing
    | over (allies) = Just enemies
    | over (enemies) = Just allies
    | otherwise = battle (formationFix(multiHeal 20 (haskellBlast((fight enemies allies))))) (formationFix(fight allies enemies))

data OneVOne = Winner String | You Health OneVOne | HaskellMage Health OneVOne deriving Eq

instance Show OneVOne where
    show param = "<" ++ showParam param ++ ">" where
        showParam (Winner winner) = "|| Winner " ++ (winner) ++ " ||"
        showParam (You health oneVOneRest) = "You " ++ (show health) ++ "; " ++ (showParam oneVOneRest)
        showParam (HaskellMage health oneVOneRest) = "HaskellMage " ++ (show health) ++ "; " ++ (showParam oneVOneRest)


finalBattle :: Health -> Health -> OneVOne
finalBattle 0 0 = HaskellMage 0 (Winner "You")
finalBattle 0 youHealth = HaskellMage 0 (Winner "You")
finalBattle mageHealth 0 = You 0 (Winner "HaskellMage")
finalBattle mageHealth youHealth =
    case youHealth > mageHealth of
        True -> mageCase youHealth mageHealth
        False -> mageCase mageHealth youHealth

youCase :: Health -> Health -> OneVOne
youCase mageHealth youHealth =
    case youHealth < 4 of
        True -> You youHealth (mageCase mageHealth (youHealth * 4))
        False ->
            case mageHealth > 15 of
                True -> You youHealth (mageCase (mageHealth * 3 `div` 5) youHealth)
                False ->
                    case mageHealth - 9 <= 0 of
                        True -> You youHealth (HaskellMage 0 (Winner "You"))
                        False -> You youHealth (mageCase (mageHealth - 9) youHealth)

mageCase :: Health -> Health -> OneVOne
mageCase mageHealth youHealth =
    case mageHealth < 4 of
        True -> HaskellMage mageHealth (youCase (mageHealth * 4) (youHealth `div` 2))
        False ->
            case youHealth > 20 of
                True -> HaskellMage mageHealth (youCase mageHealth (youHealth * 3 `div` 4))
                False ->
                    case youHealth - 11 <= 0 of
                        True -> HaskellMage mageHealth (You 0 (Winner "HaskellMage"))
                        False -> HaskellMage mageHealth (youCase mageHealth (youHealth - 11))


