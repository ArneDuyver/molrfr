-- haskell_tutorial.hs
-- A gentle introduction to practical Haskell with examples
-- Focus: function basics, recursion, strings, show, round, if/else, case, let, datatypes, Yampa basics

{-# LANGUAGE Arrows, DeriveGeneric #-}

module Main where

import GHC.Generics (Generic)
import FRP.Yampa

-- | A simple datatype example
-- Think of this like a small struct or class in other languages
data TargetState = TargetState
  { xCoor :: Double
  , yCoor :: Double
  , width :: Double
  } deriving (Show, Generic)

------------------------------------------------------------
-- 1. Function Basics
------------------------------------------------------------

-- Simple function: adds two numbers
add :: Int -> Int -> Int
add a b = a + b

-- Function with an if/else expression
describeNumber :: Int -> String
describeNumber n =
  if n > 0 then "Positive"
  else if n < 0 then "Negative"
  else "Zero"

describeNumberTwo :: Int -> String
describeNumberTwo n
    | n > 0 = "Positive"
    | n < 0 = "Negative"
    | otherwise = "Zero"

------------------------------------------------------------
-- 2. Recursion Basics
------------------------------------------------------------

-- A simple recursive factorial function
factorial :: Int -> Int
factorial n =
  if n <= 1 then 1
  else n * factorial (n - 1)

------------------------------------------------------------
-- 3. Strings, ++, show, round, etc.
------------------------------------------------------------

stringExample :: String
stringExample = "Hello" ++ ", world!"  -- String concatenation

showExample :: String
showExample = "The number is: " ++ show (round 3.6)  -- round Double and convert to String

------------------------------------------------------------
-- 4. Case / Default (pattern matching)
------------------------------------------------------------

describeList :: [a] -> String
describeList lst =
  case lst of
    [] -> "Empty list"
    [x] -> "Single element"
    _ -> "More than one element"

------------------------------------------------------------
-- 5. let and when not needed
------------------------------------------------------------

-- You can use 'let' to define local variables inside an expression.
calculateArea :: Double -> Double -> Double
calculateArea width height =
  let area = width * height
  in area

-- But you don’t need 'let' at the top level or inside a 'where' clause:
calculateArea2 :: Double -> Double -> Double
calculateArea2 width height = area
  where
    area = width * height

------------------------------------------------------------
-- 6. Working with our datatype TargetState
------------------------------------------------------------

-- Creating an object (record syntax)
target1 :: TargetState
target1 = TargetState { xCoor = 1.0, yCoor = 2.0, width = 0.5 }

-- Accessing data from a record
getX :: TargetState -> Double
getX t = xCoor t

-- Modify or create a new TargetState based on an old one
moveRight :: TargetState -> Double -> TargetState
moveRight t dx = t { xCoor = xCoor t + dx }

------------------------------------------------------------
-- 7. Yampa Basics
------------------------------------------------------------

-- | 'time' is a built-in signal function giving the current simulation time
-- | 'arr' lifts a pure function to a signal function
-- | '<-<' connects signal functions (arrow notation)

-- Example: compute distance from origin as time goes on
distanceSF :: SF TargetState Double
distanceSF = arr (\t -> sqrt (xCoor t ** 2 + yCoor t ** 2))

-- Example using 'proc' notation and multiple SFs
-- This integrates velocity to get position over time
movingTargetSF :: SF (Double, Double) TargetState
movingTargetSF = proc (vx, vy) -> do
  x <- integral -< vx
  y <- integral -< vy
  let w = 0.5
  returnA -< TargetState x y w

-- Example of accumulating values from events
-- Each event contains a value to add to the running total
counterSF :: SF (Event Int) Int
counterSF = accumHoldBy (+) 0

-- Example of hold: remember last value until next event
-- Starts with initial value 0.0, updates when events occur
holdExample :: SF (Event Double) Double
holdExample = hold 0.0

-- Example of iPre: previous value (with initial value)
-- Delays the signal by one time step
iPrevExample :: SF Double Double
iPrevExample = iPre 0.0

-- Example using 'proc' notation with derivative
-- This computes velocity from position over time
velocityFromPositionSF :: SF TargetState (Double, Double)
velocityFromPositionSF = proc target -> do
  vx <- derivative -< xCoor target
  vy <- derivative -< yCoor target
  returnA -< (vx, vy)

------------------------------------------------------------
-- 8. Main function to run small tests
------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "--- Basic Function Examples ---"
  putStrLn ("add 3 4 = " ++ show (add 3 4))
  putStrLn ("describeNumber (-5) = " ++ describeNumber (-5))
  putStrLn ("factorial 5 = " ++ show (factorial 5))
  putStrLn ("stringExample = " ++ stringExample)
  putStrLn ("showExample = " ++ showExample)

  putStrLn "\n--- Case and let Examples ---"
  putStrLn ("describeList [1,2] = " ++ describeList [1,2])
  putStrLn ("calculateArea 3 4 = " ++ show (calculateArea 3 4))

  putStrLn "\n--- Datatype Examples ---"
  putStrLn ("target1 = " ++ show target1)
  putStrLn ("xCoor target1 = " ++ show (getX target1))
  let moved = moveRight target1 2.0
  putStrLn ("moveRight target1 2.0 = " ++ show moved)

  putStrLn "\n--- Yampa Example (distanceSF) ---"
  let input = TargetState 3 4 0.5
  let output = (sqrt (xCoor input ** 2 + yCoor input ** 2))
  putStrLn ("Distance of target from origin = " ++ show output)

  putStrLn "\nAll done!"
