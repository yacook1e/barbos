type Name = String
type Satiety = Int
type Mood = Int
type Days = Int
type Fussiness = Int

data Breed = Yard | Siamese | MaineCoon | Sphynx | British | Ginger deriving (Show, Eq)

cat :: (Name, Satiety, Mood, Days, Fussiness, Breed) -> ((Name, Satiety, Mood, Days, Fussiness, Breed) -> a) -> a
cat state = \msg -> msg state

projName (n, _, _, _, _, _) = n
projSatiety (_, s, _, _, _, _) = s
projMood (_, _, m, _, _, _) = m
projDays (_, _, _, d, _, _) = d
projFastidiousness (_, _, _, _, f, _) = f
projBreed (_, _, _, _, _, b) = b

getName thisCat = thisCat projName
getSatiety thisCat = thisCat projSatiety
getMood thisCat = thisCat projMood
getDays thisCat = thisCat projDays
getFastidiousness thisCat = thisCat projFastidiousness
getBreed thisCat = thisCat projBreed

feed thisCat num = thisCat (\(n, s, m, d, f, b) ->
    cat (n, min 100 (s + num), m, d, f, b))

pet thisCat num = thisCat (\(n, s, m, d, f, b) ->
    cat (n, s, min 100 (m + num), d, f, b))

printCatInfo thisCat = thisCat (\(n, s, m, d, f, b) ->
    "Кличка: " ++ n ++ ", Сытость: " ++ show s ++ 
    ", Настроение: " ++ show m ++ ", Дней живёт в общаге: " ++ show d ++
    ", Привередливость: " ++ show f ++ ", Порода: " ++ show b)

simulateSurvival thisCat = thisCat (\(n, s, m, d, f, b) -> go n s m d f b)
  where
    go n s m d f b 
      | s <= 0 || m <= 0 = (n,d)
      | otherwise = go n (max 0 (s - f)) (max 0 (m - f)) (d + 1) f b

groupSurvival cats = map simulateSurvival cats

findWinner cats =
  case groupSurvival cats of
    [] -> "В общаге никого нет."
    xs -> let (winner, days) = foldr1 (\(n1,d1) (n2,d2) -> if d1 >= d2 then (n1,d1) else (n2,d2)) xs
          in winner ++ " прожил " ++ show days ++ " дней"

main = do
    let bard = cat ("Бард", 60, 80, 0, 5, British)
    let mathew = cat ("Матвей", 70, 70, 0, 8, Siamese)
    let naruto = cat ("Наруто", 90, 90, 0, 12, MaineCoon)
    let cats = [bard, mathew, naruto]

    putStrLn $ printCatInfo bard
    let fedbard = feed bard 20
    putStrLn $ printCatInfo fedbard
    let petbard = pet bard 15
    putStrLn $ printCatInfo petbard

    putStrLn "\n Выживание в общеге"
    let res = groupSurvival cats
    mapM_ (\(n,d) -> putStrLn $ n ++ " прожил: " ++ show d ++ " дней") res
    putStrLn $ findWinner cats