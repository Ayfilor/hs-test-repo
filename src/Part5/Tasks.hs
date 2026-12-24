module Part5.Tasks where

import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f result []     = result
myFoldl f result (x:xs) = myFoldl f (f result x) xs

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f result []     = result
myFoldr f result (x:xs) = f x (myFoldr f result xs)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr (\x result -> f x : result) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr (\x result -> f x ++ result) []

myConcat :: [[a]] -> [a]
myConcat xs = myFoldr (\x result -> x ++ result) [] xs

myReverse :: [a] -> [a]
myReverse xs = myFoldl (\x result -> result : x) [] xs

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\x result -> if p x then x : result else result) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr (\x (yes, no) -> if p x then (x : yes, no) else (yes, x : no)) ([], [])

