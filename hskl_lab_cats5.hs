type Name = String
type Satiety = Int
type Mood = Int
type Days = Int
type Fastidiousness = Int

data Breed = Yard | Siamese | MaineCoon | Sphynx | British | Ginger deriving (Show, Eq)

data Cat = Cat
  {catName :: Name
  , catSatiety :: Satiety
  , catMood :: Mood
  , catDays :: Days
  , catFastidiousness :: Fastidiousness
  , catBreed :: Breed
  } deriving (Show)

feed :: Cat -> Int -> Cat
feed cat amount = cat { catSatiety = min 100 (catSatiety cat + amount) }

pet :: Cat -> Int -> Cat
pet cat amount = cat { catMood = min 100 (catMood cat + amount) }

printCatInfo :: Cat -> String
printCatInfo thisCat =
  "Кличка: " ++ catName thisCat ++ ", Сытость: " ++ show (catSatiety thisCat) ++
  ", Настроение: " ++ show (catMood thisCat) ++ ", Дней живёт: " ++ show (catDays thisCat) ++
  ", Привередливость: " ++ show (catFastidiousness thisCat) ++ ", Порода: " ++ show (catBreed thisCat)

simulateSurvival :: Cat -> (Name, Days)
simulateSurvival thisCat = go (catSatiety thisCat) (catMood thisCat) 0
  where
    go s m d
      | s <= 0 || m <= 0 = (catName thisCat,d)
      | otherwise = go (max 0 (s - catFastidiousness thisCat)) (max 0 (m - catFastidiousness thisCat)) (d + 1)

groupSurvival :: [Cat] -> [(Name, Days)]
groupSurvival cats = map simulateSurvival cats

findWinner :: [Cat] -> String
findWinner cats =
  case groupSurvival cats of
    [] -> "В общаге никого нет."
    xs -> let (n, d) = foldr1 (\(n1,d1) (n2,d2) -> if d1 >= d2 then (n1,d1) else (n2,d2)) xs
          in n ++ " прожил " ++ show d ++ " дней"

main = do
    let bard = Cat { catName = "Бард", catSatiety = 60, catMood = 80, catDays = 0, catFastidiousness = 5, catBreed = British } 
    let mathew = Cat { catName = "Матвей", catSatiety = 70, catMood = 70, catDays = 0, catFastidiousness = 8, catBreed = Siamese } 
    let naruto = Cat { catName = "Наруто", catSatiety = 90, catMood = 90, catDays = 0, catFastidiousness = 12, catBreed = MaineCoon } 
    let cats = [bard, mathew, naruto]

    putStrLn $ printCatInfo bard
    let fedBard = feed bard 20
    putStrLn $ printCatInfo fedBard
    let petBard = pet bard 15
    putStrLn $ printCatInfo petBard

    let res = groupSurvival cats
    mapM_ (\(n,d) -> putStrLn $ n ++ " прожил: " ++ show d ++ " дней") res
    putStrLn $ findWinner cats