module Main where
import ShiftDate

main :: IO ()
main = do
  print (adjust_date (10,1,2024) 5)
  print (adjust_date (28,2,2023) 3)
  print (adjust_date (28,12,2024) 5)
  print (adjust_date (28,2,2000) 1)
  print (adjust_date (28,2,1900) 1)
  print (adjust_date (3,3,2023) (-5))
  print (adjust_date (2,1,2024) (-5))
  print (adjust_date (31,11,2024) 0) --should error
  print (adjust_date (10,1,2024) 30) --should error
  print (adjust_date (31,12,3000) 1) --should error

