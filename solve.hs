{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

import Control.Concurrent.Async
import Control.DeepSeq (NFData)
import Control.Monad (foldM, zipWithM_)
import Criterion.Main
import Data.Fixed
import Data.List (intercalate)
import Data.Ratio (denominator, numerator, (%))
import Data.Tuple.Extra (thd3)
import Data.Vector.Unboxed qualified as V
import Debug.Trace
import GHC.Conc (numCapabilities)
import System.Random.MWC
import System.Random.MWC.Distributions (bernoulli)

-- https://hackage.haskell.org/package/monad-loops-0.4.3/docs/src/Control-Monad-Loops.html#iterateUntilM
-- Yields the result of applying f until p holds.
iterateUntilM :: (Monad m) => (a -> Bool) -> (a -> m a) -> a -> m a
iterateUntilM p f = go
  where
    go !v
      | p v = return v
      | otherwise = f v >>= go

-- alpha, value, q
newtype State a = State (a, a, a)
  deriving (Show, Eq, NFData)

approxAlpha :: (Real a) => State a -> Double
approxAlpha (State (a, _, _)) = realToFrac a

alpha :: (Fractional a) => a -> a -> a -> a
alpha v_b v_s p = (4 * p - v_s * p) / (v_b - v_s + 4 * p - v_s * p)

value :: (Fractional a) => a -> a -> a -> a
value v_b v_s alpha = alpha * (v_b - v_s) + v_s

calculateStates :: (Fractional a) => a -> [State a]
calculateStates p = allStates
  where
    allStates = map getState [0 .. 19]
    getValue b s = let (State (_, v, _)) = allStates !! (b * 4 + s) in v
    getQ b s = let (State (_, _, q)) = allStates !! (b * 4 + s) in q

    getState i
      | b == 4 = State (0, 1, 0)
      | s == 3 = State (0, 0, 0)
      | otherwise =
          let v_b = getValue (b + 1) s
              v_s = getValue b (s + 1)
              alpha' = alpha v_b v_s p
              value' = value v_b v_s alpha'
           in State (alpha', value', calculateQ b s alpha')
      where
        b = i `div` 4
        s = i `mod` 4

        calculateQ 3 2 _ = 1
        calculateQ b s a =
          let q_b = getQ (b + 1) s
              q_s = getQ b (s + 1)
           in (a * ((a * q_b) + ((1 - a) * q_s))) + ((1 - a) * ((a * q_s) + ((1 - a) * (1 - p) * q_s)))

topQ (State (_, _, q) : _) = q
topQ _ = -1

calculateQ :: Pico -> Pico
calculateQ = topQ . calculateStates

tolerance :: Pico
tolerance = MkFixed 2

-- tolerance = 0.01

maxQ :: Pico -> Pico -> Pico
maxQ l r
  | r - l <= tolerance = (l + r) / 2
  | otherwise =
      let m1 = l + (r - l) / 3
          m2 = r - (r - l) / 3
          q1 = calculateQ m1
          q2 = calculateQ m2
       in if q1 > q2
            then maxQ l m2
            else maxQ m1 r

runSimulation :: GenIO -> Double -> V.Vector Double -> IO Bool
runSimulation gen p alphas = do
  -- gen <- createSystemRandom
  finalState <- iterateUntilM isDone (step gen) (0, 0)
  -- traceM $ "final " ++ show finalState
  return $ finalState == (3, 2)
  where
    getAlpha :: Int -> Int -> Double
    getAlpha b s = alphas V.! (b * 4 + s)

    isDone :: (Int, Int) -> Bool
    isDone (-1, -1) = True
    isDone (3, 2) = True
    isDone (b, s) = b >= 4 || s >= 3

    step :: GenIO -> (Int, Int) -> IO (Int, Int)
    step gen (b, s) =
      let alphaVal = getAlpha b s
       in (,,)
            <$> bernoulli alphaVal gen
            <*> bernoulli alphaVal gen
            <*> bernoulli p gen
            >>= \(waits, ball, homeRun) ->
              pure $! case (waits, ball, homeRun) of
                (True, True, _) -> (b + 1, s) -- ball
                (True, False, _) -> (b, s + 1) -- strike
                (False, True, _) -> (b, s + 1) -- ball when swinging
                (False, False, False) -> (b, s + 1) -- missed
                (False, False, True) -> (-1, -1) -- home run

runSimulationsBatch :: Int -> Double -> V.Vector Double -> IO Int
runSimulationsBatch count p alphas = do
  gen <- createSystemRandom
  foldM
    ( \acc _ -> do
        result <- runSimulation gen p alphas
        return $! if result then acc + 1 else acc
    )
    0
    [1 .. count]

qSimulations = 100_000

chunkSize = qSimulations `div` numCapabilities

simQ :: (RealFrac a) => a -> IO (Int, a)
simQ p = do
  let approxP = realToFrac p
      states = calculateStates p
      alphas = V.fromList . map approxAlpha $ states

  -- let results = replicate qSimulations (runSimulation approxP alphas) `using` parListChunk chunkSize rdeepseq
  results <- replicateConcurrently numCapabilities (runSimulationsBatch chunkSize approxP alphas)

  return (sum results, topQ states)

-- main =
--   defaultMain
--     [ bgroup
--         "states"
--         [ bench "double" $ nf calculateStates (0.5 :: Double),
--           bench "float" $ nf calculateStates (0.5 :: Float),
--           bench "rational" $ nf calculateStates (0.5 :: Rational)
--         ],
--       bgroup
--         "simQ"
--         [ bench "par" $ nfAppIO simQ (0.5 :: Double)
--         ]
--     ]

-- main =
--   defaultMain
--     [ bgroup "calculateQ" [bench "0.5" $ nf calculateQ (0.5 :: Pico)]
--     ]

granu = 0.001 :: Rational

upper = 1

lower = 0.00000001

ps = takeWhile (<= upper) $ iterate (+ granu) lower

display _ 0 = "0"
display len rat = (if num < 0 then "-" else "") ++ shows d ("." ++ take len (go next))
  where
    (d, next) = abs num `quotRem` den
    num = numerator rat
    den = denominator rat

    go 0 = "0"
    go x =
      let (d, next) = (10 * x) `quotRem` den
       in shows d (go next)

rational10dp :: Rational -> String
rational10dp = display 12

main =
  zipWithM_
    ( \p q ->
        putStrLn $
          rational10dp p
            ++ ","
            ++ rational10dp (fromIntegral (fst q) % fromIntegral (numCapabilities * chunkSize))
            ++ ","
            ++ rational10dp (snd q)
    )
    ps
    =<< mapM simQ ps

-- main = print $ maxQ 0 1

showStates ss = do
  putStrLn . unlines . zipWith go [0 ..] $ ss
  putChar '\n'
  putStrLn $ "[" ++ intercalate "," (map (fmtNum . (\(State (a, _, _)) -> a)) ss) ++ "]"
  where
    go i (State (a, v, q)) =
      show (i `div` 4, i `mod` 4)
        ++ " "
        ++ fmtNum a
        ++ " "
        ++ fmtNum v
        ++ " "
        ++ fmtNum q

    places = 10
    fmtNum x = take (places + 2) $ display places x ++ repeat '0'
