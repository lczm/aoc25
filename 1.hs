import Debug.Trace (traceShow)

data AccumulatorState = AccumulatorState
  { currentValue :: Int,
    totalCount :: Int
  }
  deriving (Show)

initialState :: AccumulatorState
initialState = AccumulatorState 50 0

parseInstruction :: String -> (Char, Int)
parseInstruction (direction : value) = (direction, read value)

invert :: Int -> Int
invert x = (100 - x) `mod` 100

processLine :: AccumulatorState -> String -> AccumulatorState
processLine state line =
  traceShow state $
    let (direction, value) = parseInstruction line
        (quotient, remainder) =
          if direction == 'L'
            then
              let start = invert (currentValue state)
                  (w, r) = (start + value) `divMod` 100
               in (w, invert r)
            else
              -- set quotient remainder
              (currentValue state + value) `divMod` 100
     in traceShow ("Instruction : " ++ show (direction, value) ++ " | Wraps: " ++ show quotient) $
          state {currentValue = remainder, totalCount = totalCount state + quotient}

main :: IO ()
main = do
  content <- fmap lines (readFile "1.input")
  let finalState = foldl processLine initialState content
  print finalState
