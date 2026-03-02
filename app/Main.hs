module Main where

import Data.Array (Array, listArray, (!))
import Data.List (maximumBy)
import Data.Map.Strict (fromListWith, toAscList)
import Data.Ord (comparing)
import Numeric (showFFloat)

-- Part 1
newtype Probability a
    = Probability { getProbabilities :: [(a, Double)] }
    deriving Show

instance Functor Probability where
    fmap f (Probability xs) = Probability [(f a, p) | (a, p) <- xs]

instance Applicative Probability where
    pure a = Probability [(a, 1.0)]
    Probability fs <*> Probability xs = Probability [(f a, pf * pa) | (f, pf) <- fs, (a, pa) <- xs]

instance Monad Probability where
    Probability xs >>= f = Probability [(b, pa * pb) | (a, pa) <- xs, (b, pb) <- getProbabilities (f a)]

roll :: Probability Int
roll = Probability [(i, 1/6) | i <- [1..6]]

-- Part 2
normalize :: (Ord a) => Probability a -> Probability a
normalize (Probability xs) =
    Probability (toAscList ( fromListWith (+) xs ) )

twoRolls :: Probability Int
twoRolls = do 
    a <- roll
    b <- roll
    pure (a + b)

-- Part 3
rollDice :: Int -> Probability Int
rollDice n = arr ! n
    where
        arr = listArray (1, n) [go i | i <- [1..n]]
        go 1 = roll
        go k = normalize (addRoll (arr ! (k-1)))
        addRoll prev = do
            x <- prev
            y <- roll
            return (x + y)

mode :: (Ord a) => Probability a -> a
mode (Probability xs) = fst $ maximumBy (comparing snd) xs

-- Part 4
rollingStones :: Array Int (Probability Int)
rollingStones = arr
    where
        arr = listArray (0, 50) [go n | n <- [0..50]]
        go 0 = Probability [(0, 1.0)]
        go n = normalize $ do
            r <- roll
            k <- arr ! max 0 (n - r)
            return (1 + k)

winProbability :: Int -> Double
winProbability n =
    sum [p | (k, p) <- getProbabilities (rollingStones ! n), odd k]

showPct :: Double -> String
showPct p = showFFloat (Just 2) (p * 100) "%"

printProbability :: (Show a) => Probability a -> IO ()
printProbability (Probability xs) =
    mapM_ (\(a, p) -> putStrLn $ "  " ++ show a ++ ": " ++ showPct p) xs

main :: IO ()
main = do
    putStrLn "normalize twoRolls:"
    printProbability (normalize twoRolls)
    putStrLn ""
    putStrLn $ "mode of rollDice 100: " ++ show (mode (rollDice 100))
    putStrLn ""
    putStrLn "Rolling Stones (P1 win probability)"
    mapM_ (\n -> putStrLn $ show n ++ ": " ++ showPct (winProbability n)) [2..50]
