import Data.Fixed

-- alpha, value, q
newtype State a = State (a, a, a)
  deriving (Show, Eq)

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

calculateQ :: Pico -> Pico
calculateQ = topQ . calculateStates
  where
    topQ (State (_, _, q) : _) = q
    topQ _ = -1

tolerance :: Pico
-- tolerance = 0.01
tolerance = MkFixed 2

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

main = print $ maxQ 0 1
