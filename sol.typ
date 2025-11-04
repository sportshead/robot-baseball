#import "@preview/lilaq:0.5.0" as lq
#import "@preview/cetz:0.4.2": canvas, draw, tree

#set page(margin: (y: 2.25cm))

= Robot Baseball

Each state $S$ can be denoted as a tuple $(b, s)$ such that $b in [0, 4], s in [0, 3]$, with
the initial state $S_0 = (0, 0)$. The home run state is denoted as $("HR")$.

The terminal states are as follows, with their associated values:
- $(4, s) = 1$
- $(b, 3) = 0$
- $("HR") = 4$

For any non-terminal state $(b, s)$:

Let $alpha$ be the probability that the pitcher throws a ball, and $beta$ be the probability the batter waits.

#align(center)[#canvas({
  import draw: *

  set-style(content: (padding: 0.5em))
  tree.tree(
    (
      $(b, s)$,
      (
        [wait],
        (
          [ball],
          $(b+1, s)$,
        ),
        (
          [strike],
          $(b, s+1)$,
        ),
      ),
      (
        [swing],
        (
          [ball],
          $(b, s+1)$,
        ),
        (
          [strike],
          ([home run], $("HR")$),
          ([missed], $(b,s+1)$),
        ),
      ),
    ),
  )
})]

For a mixed strategy Nash equilibrium to exist,
each player takes the action that causes the opponent to be indifferent
(that is, the payoffs for all of the opponents' actions are equivalent).

Let the value of state $(b+1, s) = V_b$,
the value of $(b, s+1) = V_s$. The value of $("HR") = 4$.

Consider the payoffs for the batter:
#align(center, grid(
  columns: 2,
  align: center,
  gutter: 1cm,

  $
    EE["wait"] & = alpha V_b + (1-alpha) V_s \
               & = alpha V_b - alpha V_s + V_s \
  $,
  $
    EE["swing"] & = alpha V_s + (1-alpha)(4p + (1-p)V_s) \
                & = alpha V_s + (1-alpha)(4p + V_s - p V_s) \
                & = alpha V_s + (1-alpha)(V_s + (4-V_s)p) \
                & = alpha V_s - alpha V_s + V_s + (1-alpha)(4-V_s)p \
                & = V_s + (1-alpha)(4-V_s)p \
  $,
))

For an equilibrium to exist, $EE["wait"] = EE["swing"]$:
$
                      EE["wait"] & = EE["swing"] \
     alpha V_b - alpha V_s + V_s & = V_s + (1-alpha)(4-V_s)p \
           alpha V_b - alpha V_s & = (1-alpha)(4-V_s)p \
           alpha V_b - alpha V_s & = 4p - V_s p - alpha 4p + alpha V_s p \
  alpha (V_b - V_s + 4p - V_s p) & = 4p - V_s p \
                           alpha & = (4p - V_s p)/(V_b - V_s + 4p - V_s p) \
$

So the overall expected payoff $V = EE["wait"] = EE["swing"]$. Now consider the payoff for the pitcher.

#align(center, grid(
  columns: 2,
  align: center,
  gutter: 1cm,

  $
    EE["ball"] & = beta V_b + (1-beta) V_s \
               & = beta V_b - beta V_s + V_s \
  $,
  $
    EE["strike"] & = beta V_s + (1-beta)(4p + (1-p)V_s) \
                 & = V_s + (1-beta)(4-V_s)p \
  $,
))

It can be observed that $EE["wait"]$ and $EE["ball"]$ have the same equations
(replacing $alpha$ with $beta$), as do $EE["swing"]$ and $EE["strike"]$. Hence
it can be concluded $alpha = beta$.

Consider the state $(3, 2)$:
#align(center)[#canvas({
  import draw: *

  set-style(content: (padding: 0.5em))
  tree.tree(
    (
      $(3, 2)$,
      $(4, 2) = 1$,
      $(3, 3) = 0$,
      $("HR") = 4$,
    ),
  )
})]

Now $alpha$ at this state $(3, 2)$ can be calculated for a certain $p$.
Hence the expected payoff at this state $V_(3,2)$ can be calculated. Now consider the
state $(2, 2)$:
#align(center)[#canvas({
  import draw: *

  set-style(content: (padding: 0.5em))
  tree.tree(
    (
      $(2, 2)$,
      $(3, 2) = V_(3,2)$,
      $(2, 3) = 0$,
      $("HR") = 4$,
    ),
  )
})]

Since $V_(3,2)$ has already been calculated, $alpha$ and hence $V$ can also be calculated at $(2, 2)$.
Repeating this process, we can calculate $alpha$ and $V$ for each state recursively until we reach the initial state $(0, 0)$:

```hs
-- alpha, value
newtype State a = State (a, a)
  deriving (Show, Eq)

alpha :: (Fractional a) => a -> a -> a -> a
alpha v_b v_s p = (4 * p - v_s * p) / (v_b - v_s + 4 * p - v_s * p)

value :: (Fractional a) => a -> a -> a -> a
value v_b v_s alpha = alpha * (v_b - v_s) + v_s

calculateStates :: (Fractional a) => a -> [State a]
calculateStates p = allStates
  where
    allStates = map getState [0 .. 19]
    getValue b s = let (State (_, v)) = allStates !! (b * 4 + s) in v

    getState i
      | b == 4 = State (0, 1)
      | s == 3 = State (0, 0)
      | otherwise =
          let v_b = getValue (b + 1) s
              v_s = getValue b (s + 1)
              alpha' = alpha v_b v_s p
              value' = value v_b v_s alpha'
           in State (alpha', value')
      where
        b = i `div` 4
        s = i `mod` 4
```

Similarly $q$ can also be solved recursively. For any state $(b,s)$, let the
value of $q$ at $(b+1, s) = q_b$, the value of $q$ at $(b, s+1) = q_s$. $q = 1$
at $(3, 2)$ and $q = 0$ for home runs and terminal states.

So:
$
  q & = beta (alpha q_b + (1-alpha) q_s) + (1-beta) (alpha q_s + (1-alpha)(1-p)q_s) \
$

Since $alpha = beta$:
$
  q & = alpha (alpha q_b + (1-alpha) q_s) + (1-alpha) (alpha q_s + (1-alpha)(1-p)q_s) \
$

After expanding `State` to store $q$ as well, we add this logic to `calculateStates`:
```hs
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
```

Now we can write a trivial ```hs calculateQ :: Pico -> Pico``` to solve for $q$ from some $p$:
```hs
calculateQ = topQ . calculateStates
  where
    topQ (State (_, _, q) : _) = q
    topQ _ = -1
```

We can run `calculateQ` for a range of values $p in [0, 1]$ to observe the behaviour of $p$ on $q$.
To verify the calculated $q$ values, we can run a Monte Carlo simulation to approximate $q$ for a certain $p$.
```hs
runSimulation :: GenIO -> Double -> V.Vector Double -> IO Bool
runSimulation gen p alphas = do
  finalState <- iterateUntilM isDone (step gen) (0, 0)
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
                (True, True, _)       -> (b + 1, s) -- ball
                (True, False, _)      -> (b, s + 1) -- strike
                (False, True, _)      -> (b, s + 1) -- ball when swinging
                (False, False, False) -> (b, s + 1) -- missed
                (False, False, True)  -> (-1, -1)   -- home run
```

We can plot the results on a graph:

#let (p, sim, calc) = lq.load-txt(read("data.csv"))
#lq.diagram(
  width: 100%,
  height: 50%,

  xlabel: $p$,
  ylabel: $q$,

  xlim: (0, 1),

  lq.plot(p, sim, label: [simulated], mark: "x"),
  lq.plot(p, calc, label: [calculated]),
)

The simulated $q$ values are in line with the calculated $q$ values.
From the graph we can observe that the relationship of $p$ and $q$ ($forall p in [0, 1]$) is that of
a unimodal function, with a global maximum at $p approx 0.23$.

Since the relationship of $p$ and $q$ is unimodal we can apply ternary search to maximise $q$ from $p$.
```hs
-- 1 Pico = 10^-12
tolerance :: Pico
tolerance = MkFixed 2 -- 2*10^-12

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
```

We can hence find the $p$ that maximises $q$ for $p in [0, 1]$:
```hs
main = print $ maxQ 0 1
```

Running our program is relatively quick (ternary search is $O(log_3 n)$, so there are $log_3 10^12 approx 25.2$ iterations):

```
$ ghc solve.hs -O2 && time ./solve
[1 of 2] Compiling Main             ( solve.hs, solve.o ) [Source file changed]
[2 of 2] Linking solve [Objects changed]
0.226973389520

real	0m0.018s
user	0m0.003s
sys	0m0.004s
```

With this optimal $p$ we can use `calculateQ`, and check that it is in fact the maximum:
```
$ ghci solve.hs
GHCi, version 9.8.4: https://www.haskell.org/ghc/  :? for help
[1 of 2] Compiling Main             ( solve.hs, interpreted )
Ok, one module loaded.
ghci> calculateQ 0.226973389520
0.295967993367
ghci> calculateQ 0.226973389521
0.295967993366
ghci> calculateQ 0.226973389519
0.295967993367
Leaving GHCi.
```

#text(size: 18pt)[
  $
    therefore #box(stroke: 1pt, inset: (x: 4pt), outset: (y: 6pt))[$q = 0.2959679934$] "(10 d.p.)"
  $
]
