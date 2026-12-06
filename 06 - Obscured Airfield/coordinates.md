### Idea

For Part 2, we can find two adjacent corners in the grid and mark them as having virtual coordinates `(0,0)` and `(n,0)`. Then, for any given point `p`, we can calculate the Manhattan distance from the two corners and find its own virtual coordinates.

Once we have both real and virtual coordinates of points `1`, `2`, and `3`; we can then find the transformation between these two coordinate systems by solving the system of linear equations - 2 equations for each of 3 points, in total 6 equations of this form:

```
X = a*x + b*y + tx
Y = c*x + d*y + ty
```

For these 6 equations there are 6 unkowns - `a`, `b`, `c`, `d`, `tx`, and `ty`.

### Finding virtual coordinates

I build the graph the same way as in Part 1, and find it's corners:

```hs
ghci> entries <- lines <$> readFile "input.txt"
ghci> edges = concatMap parseEntry entries
ghci> graph = buildGraph edges
ghci> Map.keys (Map.filter (\s -> length s == 2) graph)
[169,593,1166,1375]
```

I introduce the following `distance` function which finds distance between any two given points in the input graph:

```hs
distance :: Graph -> Int -> Int -> Int
distance graph src dst = go 0 [src] (Set.singleton src) 
  where
    go distance wave seen
      | elem dst wave = distance
      | otherwise =
          let next = Set.unions [Map.findWithDefault Set.empty node graph | node <- wave]
              new = Set.difference next seen
              seen' = Set.union seen new
          in go (distance + 1) (Set.toList new) seen'
```

The input graph has `1681` nodes (`41x41` grid), so a distance between two adjacent corners should be `40`. Nodes `169` and `1166` satisfy this:

```hs
ghci> distance graph 169 1166
40
```

Now we can find all the distances between corners and points of interest (`1`, `2`, `3`, and `2026`):

```hs
ghci> mapM_ print ["Dist betweeen " ++ show (a, b) ++ " is " ++ show (distance graph a b) | a <- [1, 2, 3, 2026], b <- [169, 1166]] 
"Dist betweeen (1,169) is 17"
"Dist betweeen (1,1166) is 49"
"Dist betweeen (2,169) is 64"
"Dist betweeen (2,1166) is 38"
"Dist betweeen (3,169) is 13"
"Dist betweeen (3,1166) is 35"
"Dist betweeen (2026,169) is 50"
"Dist betweeen (2026,1166) is 40"
```

Consider the two distances for point `1`. First finding yields `y = x - 17` and second yields `y = -x - 9` (if we fix node `169` in `(0,0)`, and node `1166` in `(40,0)`). 

From this, we get virtual coordinates of point `1`, and identically for `2`, `3`, and `2026`:

- `1` sits on `(4,-13)`
- `2` sits on `(33,-31)`
- `3` sits on `(9,-4)`
- `2026` sits on `(25,-25)`

### Final calculation

At this point I gave the following to an LLM to find a final solution:

```py
# Points: (x, y) -> (X, Y)
# P1: (4, -13) -> (47, 30)
# P2: (33, -31) -> (29, 59)
# P3: (9, -4) -> (56, 35)
# P4: (25, -25) -> (?, ?)
```

This yielded code below:

```py
import sympy as sp

a, b, tx, c, d, ty = sp.symbols('a b tx c d ty')

eqs_x = [
    4*a - 13*b + tx - 47,
    33*a - 31*b + tx - 29,
    9*a - 4*b + tx - 56
]

eqs_y = [
    4*c - 13*d + ty - 30,
    33*c - 31*d + ty - 59,
    9*c - 4*d + ty - 35
]

sol_x = sp.solve(eqs_x, (a, b, tx))
sol_y = sp.solve(eqs_y, (c, d, ty))

print("X solution:", sol_x)
print("Y solution:", sol_y)

X4 = sol_x[a]*25 + sol_x[b]*(-25) + sol_x[tx]
Y4 = sol_y[c]*25 + sol_y[d]*(-25) + sol_y[ty]

print("4th point:", (X4, Y4))
```

Which outputs:

```
X solution: {a: 0, b: 1, tx: 60}
Y solution: {c: 1, d: 0, ty: 26}
4th point: (35, 51)
```
