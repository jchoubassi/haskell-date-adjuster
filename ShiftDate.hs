{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
module ShiftDate where

-- top-level function dec
adjust_date :: (Int, Int, Int) -> Int -> (Int, Int, Int)
adjust_date (d, m, y) offset
    | not (isValidDate (d,m,y)) =
        error "Invalid date"
    | offset < -25 || offset > 25 = 
        error "Offset must be between -25 and 25"
    | otherwise = shiftDate d m y offset 

-- check if leap year
isLeapYear :: Int -> Bool
isLeapYear year 
    | year `mod` 400 == 0 = True
    | year `mod` 100 == 0 = False
    | year `mod` 4 == 0 = True
    | otherwise = False

-- return days in momth ( based on month but also year for leap years)
daysInMonth :: Int -> Int -> Int
daysInMonth month year
    | month == 2 = if isLeapYear year then 29 else 28
    | month `elem` [1,3,5,7,8,10,12] = 31
    | month `elem` [4,6,9,11] = 30
    | otherwise = error "Invalid month"

-- check if date is valid
isValidDate :: (Int, Int, Int) -> Bool
isValidDate (d, m, y) =
    y >= 1600 && y <= 3000 && 
    m >= 1 && m <= 12 &&
    d >= 1 && d <= daysInMonth m y

-- shift date by offset
shiftDate :: Int -> Int -> Int -> Int -> (Int, Int, Int)
shiftDate d m y 0 = (d, m, y)
shiftDate d m y offset
    | y < 1600 || y > 3000 = error "Year out of range (Must be between 1600 and 3000)"
    | offset == 0 = (d, m, y)
    | offset > 0 = 
        let dInCurrentMonth = daysInMonth m y
        in if d + offset <= dInCurrentMonth
            then (d + offset, m, y)
            else
                let newM = if m == 12 then 1 else m + 1
                    newY = if m == 12 then y + 1 else y
                    remaining = offset - (dInCurrentMonth - d + 1)
                in shiftDate 1 newM newY remaining
    | otherwise =
        let prevM = if m == 1 then 12 else m - 1
            prevY = if m ==1 then y -1 else y
            dInPrevMonth = daysInMonth prevM prevY
        in if d + offset > 0
            then (d + offset, m, y)
            else
                let remaining = offset + d
                in shiftDate dInPrevMonth prevM prevY remaining
