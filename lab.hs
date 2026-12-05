import qualified Data.Set as Set

type MySet = Set.Set Int

differences :: MySet -> MySet
differences s = Set.fromList (zipWith (-) (drop 1 l) l)
  where l = Set.toList s

isInDiffs :: Int -> MySet -> Bool
isInDiffs x s = Set.member x (differences s)

diffsLength :: MySet -> Int
diffsLength s = Set.size (differences s)

minDiff :: MySet -> Maybe Int
minDiff s = Set.lookupMin (differences s)

products :: MySet -> MySet
products s = Set.fromList (zipWith (*) l (drop 1 l))
  where l = Set.toList s

productsDesc :: MySet -> [Int]
productsDesc s = Set.toDescList (products s)

diffsAsc :: MySet -> [Int]
diffsAsc s = Set.toAscList (differences s)

main :: IO ()
main = do
  let s = Set.fromList [7, 1, 8, 2, 3, 5, 9, 11]
  putStrLn ("Множество: " ++ show (Set.toList s))
  putStrLn ("1. Разности: " ++ show (Set.toList (differences s)))
  putStrLn ("2. 2 есть в разностях? " ++ show (isInDiffs 2 s))
  putStrLn ("3. Длина списка разностей: " ++ show (diffsLength s))
  putStrLn ("4. Минимальная разность: " ++ show (minDiff s))
  putStrLn ("5. Произведения: " ++ show (Set.toList (products s)))
  putStrLn ("6. Произведения по убыванию: " ++ show (productsDesc s))
  putStrLn ("7. Разности по возрастанию: " ++ show (diffsAsc s))