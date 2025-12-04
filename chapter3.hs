module Main where

-- =========================================
-- Task 1: Check if number is positive/negative/zero
-- =========================================

checkNumber :: Int -> String
checkNumber n =
    if n > 0 then "Positive"
    else if n < 0 then "Negative"
    else "Zero"

-- =========================================
-- Task 2: Determine grade using guards
-- =========================================

grade :: Int -> String
grade s
    | s >= 90 = "A"
    | s >= 80 = "B"
    | s >= 70 = "C"
    | s >= 60 = "D"
    | otherwise = "F"

-- =========================================
-- Task 3: Convert RGB to Hex using let
-- =========================================

rgbToHex :: (Int, Int, Int) -> String
rgbToHex (r, g, b) =
    let toHex n =
            let h = "0123456789ABCDEF"
                a = n `div` 16
                c = n `mod` 16
            in [h !! a, h !! c]
    in toHex r ++ toHex g ++ toHex b

-- =========================================
-- Task 4: Triangle area using Heron's formula
-- =========================================

triangleArea :: Float -> Float -> Float -> Float
triangleArea a b c =
    let s = (a + b + c) / 2
    in sqrt (s * (s - a) * (s - b) * (s - c))

-- =========================================
-- Task 5: Determine triangle type using guards
-- =========================================

triangleType :: Float -> Float -> Float -> String
triangleType a b c
    | a == b && b == c = "Equilateral"
    | a == b || b == c || a == c = "Isosceles"
    | otherwise = "Scalene"

-- =========================================
-- Task 6: Check leap year using if-then-else
-- =========================================

isLeapYear :: Int -> Bool
isLeapYear y =
    if y `mod` 400 == 0 then True
    else if y `mod` 100 == 0 then False
    else if y `mod` 4 == 0 then True
    else False

-- =========================================
-- Task 7: Season based on month
-- =========================================

season :: Int -> String
season m
    | m == 12 || m == 1 || m == 2 = "Winter"
    | m >= 3 && m <= 5 = "Spring"
    | m >= 6 && m <= 8 = "Summer"
    | m >= 9 && m <= 11 = "Autumn"
    | otherwise = "Invalid month"

-- =========================================
-- Task 8: BMI Category using where
-- =========================================

bmiCategory :: Float -> Float -> String
bmiCategory weight height
    | bmi < 18.5 = "Underweight"
    | bmi < 25   = "Normal"
    | bmi < 30   = "Overweight"
    | otherwise  = "Obese"
    where bmi = weight / (height * height)

-- =========================================
-- Task 9: Max of three numbers using let
-- =========================================

maxOfThree :: Int -> Int -> Int -> Int
maxOfThree a b c =
    let m1 = max a b
        m2 = max m1 c
    in m2

-- =========================================
-- Task 10: Palindrome using recursion + guards
-- =========================================

isPalindrome :: String -> Bool
isPalindrome s
    | length s <= 1 = True
    | head s == last s = isPalindrome (init (tail s))
    | otherwise = False

-- =========================================
-- Main Function (Runs All Tests)
-- =========================================

main :: IO ()
main = do
    putStrLn "=== HC3 Combined Program ==="

    pu
