import Data.List (nub, sort, sortBy)

type MySet = [Int]

makeSet :: [Int] -> MySet
makeSet = nub

differences :: MySet -> [Int]
differences s = zipWith (-) (drop 1 s) s

isInDiffs :: Int -> MySet -> Bool
isInDiffs x s = x `elem` differences s

diffsLength :: MySet -> Int
diffsLength s = length (differences s)

minDiff :: MySet -> Maybe Int
minDiff s
  | null d    = Nothing
  | otherwise = Just (minimum d)
  where d = differences s

products :: MySet -> [Int]
products s = zipWith (*) s (drop 1 s)

productsDesc :: MySet -> [Int]
productsDesc s = sortBy (flip compare) (products s)

diffsAsc :: MySet -> [Int]
diffsAsc s = sort (differences s)

main :: IO ()
main = do
  let s = makeSet [7, 1, 3, 5, 9, 11]
  putStrLn ("Множество: " ++ show s)
  putStrLn ("1. Разности: " ++ show (differences s))
  putStrLn ("2. 4 есть в разностях? " ++ show (isInDiffs 4 s))
  putStrLn ("3. Длина списка разностей: " ++ show (diffsLength s))
  putStrLn ("4. Минимальная разность: " ++ show (minDiff s))
  putStrLn ("5. Произведения: " ++ show (products s))
  putStrLn ("6. Произведения по убыванию: " ++ show (productsDesc s))
  putStrLn ("7. Разности по возрастанию: " ++ show (diffsAsc s))