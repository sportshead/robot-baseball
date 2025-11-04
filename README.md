# Robot Baseball

A solution for the 2025-10 Jane Street puzzle [Robot Baseball](https://www.janestreet.com/puzzles/robot-baseball-index).

Clean solution is in [clean.hs](./clean.hs), writeup in [sol.pdf](./sol.pdf).

Benchmark (M2 Macbook Air 2022):
```sh
$ hyperfine -w 10 ./clean
Benchmark 1: ./clean
  Time (mean ± σ):      15.5 ms ±   0.9 ms    [User: 2.9 ms, System: 1.8 ms]
  Range (min … max):    13.0 ms …  18.6 ms    150 runs
```
