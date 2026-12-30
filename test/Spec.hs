module Main (main) where

import Control.Monad (when)
import System.Exit (exitFailure)
import Video.ShotBudget

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
  when (expected /= actual) $ do
    putStrLn ("FAIL: " ++ label)
    putStrLn ("  expected: " ++ show expected)
    putStrLn ("  actual:   " ++ show actual)
    exitFailure

main :: IO ()
main = do
  -- Worked examples matching documented behavior
  assertEqual
    "basic cutaway quote"
    (Right (BudgetQuote 60 45 (Just 11) 2))
    (quote 105 4 [10, 5])

  assertEqual
    "plan fits but leaves too little for a 4s extra take"
    (Right (BudgetQuote 60 15 Nothing 2))
    (quote 75 4 [10, 5])

  assertEqual
    "exact minimum 4s threshold for extra take"
    (Right (BudgetQuote 60 16 (Just 4) 2))
    (quote 76 4 [10, 5])

  assertEqual
    "extra take clamped at 30s maximum"
    (Right (BudgetQuote 60 200 (Just 30) 2))
    (quote 260 4 [10, 5])

  assertEqual
    "shortfall reports negative remaining and affordable prefix"
    (Right (BudgetQuote 60 (-5) Nothing 1))
    (quote 55 4 [10, 5])

  assertEqual
    "prefix stops at first unaffordable shot without skipping ahead"
    (Right (BudgetQuote 88 (-32) Nothing 1))
    (quote 56 4 [10, 8, 4])

  assertEqual
    "empty shot list reserves nothing"
    (Right (BudgetQuote 0 40 (Just 10) 0))
    (quote 40 4 [])

  assertEqual
    "zero balance with empty list"
    (Right (BudgetQuote 0 0 Nothing 0))
    (quote 0 4 [])

  -- Custom bounds
  case mkClipBounds 2 15 of
    Left err -> assertEqual "valid custom bounds" (Right defaultBounds) (Left err)
    Right custom -> do
      assertEqual
        "custom bounds quote"
        (Right (BudgetQuote 21 69 (Just 15) 2))
        (quoteWith custom 90 3 [2, 5])
      assertEqual
        "custom bounds reject out of range"
        (Left (DurationOutOfRange 1 16 custom))
        (quoteWith custom 90 3 [2, 16])

  -- Greedy multi-clip allocation
  assertEqual
    "planExtraClips splits remaining budget"
    (Right [30, 20])
    (planExtraClips defaultBounds 260 4 [10, 5])

  assertEqual
    "planExtraClips returns empty when over budget"
    (Right [])
    (planExtraClips defaultBounds 55 4 [10, 5])

  -- Arbitrary-precision Integer arithmetic (no Int64 overflow)
  let huge = 10 ^ (25 :: Int)
  assertEqual
    "large balance without overflow"
    (Right (BudgetQuote 40 (huge - 40) (Just 30) 1))
    (quote huge 4 [10])

  -- Validation error cases
  assertEqual
    "negative balance"
    (Left (NegativeBalance (-1)))
    (quote (-1) 4 [10])

  assertEqual
    "zero rate"
    (Left (NonPositiveRate 0))
    (quote 100 0 [10])

  assertEqual
    "negative rate"
    (Left (NonPositiveRate (-4)))
    (quote 100 (-4) [10])

  assertEqual
    "duration below default minimum"
    (Left (DurationOutOfRange 0 3 defaultBounds))
    (quote 100 4 [3])

  assertEqual
    "duration above default maximum at index 2"
    (Left (DurationOutOfRange 2 31 defaultBounds))
    (quote 200 4 [5, 10, 31])

  assertEqual
    "invalid bounds lo <= 0"
    (Left (InvalidBounds 0 10))
    (mkClipBounds 0 10)

  assertEqual
    "invalid bounds lo > hi"
    (Left (InvalidBounds 12 6))
    (mkClipBounds 12 6)

  -- Sweep invariant across balances 0..200
  mapM_
    (\bal -> do
      case quote bal 4 [10, 5] of
        Left err -> do
          putStrLn ("Unexpected error for balance " ++ show bal ++ ": " ++ show err)
          exitFailure
        Right q -> do
          let expectedPrefix
                | bal < 40  = 0
                | bal < 60  = 1
                | otherwise = 2
          assertEqual ("sweep reserved " ++ show bal) 60 (reservedCredits q)
          assertEqual ("sweep remaining " ++ show bal) (bal - 60) (remainingCredits q)
          assertEqual ("sweep prefix " ++ show bal) expectedPrefix (affordableShots q)
          case extraSeconds q of
            Nothing ->
              assertEqual ("sweep no-extra " ++ show bal) True (remainingCredits q < 16)
            Just s -> do
              assertEqual ("sweep extra lower " ++ show bal) True (s >= 4 && s <= 30)
              assertEqual ("sweep extra cost " ++ show bal) True (s * 4 <= remainingCredits q)
    )
    [0 .. 200]

  putStrLn "All shot-budget tests passed."
