module CountChessPawnExclusionsTest where

import Control.Monad (unless)
import Control.Monad.State.Strict (gets, runState)
import Data.Bits ((.&.), complement, setBit, testBit)
import Data.List (foldl', sort, sortOn)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M

import CountChessPawnExclusions

check :: String -> Bool -> IO ()
check label ok = unless ok (error label)

-- This oracle assigns distinct origins by backtracking, without Hall shadows.
matchable :: Int -> Bool -> [(Int, Int)] -> Bool
matchable n black = go []
  where
    go _ [] = True
    go used ((file, rank) : rest) =
      or [go (origin : used) rest | origin <- [0 .. n - 1],
          origin `notElem` used,
          abs (origin - file) <= if black then n - 3 - rank else rank]

subsets :: Int -> [a] -> [[a]]
subsets 0 _ = [[]]
subsets _ [] = [[]]
subsets k (x : xs) = subsets k xs ++ map (x :) (subsets (k - 1) xs)

oneColorOracle :: Int -> [Integer]
oneColorOracle n =
  [M.findWithDefault 0 p counts | p <- [0 .. n]]
  where
    squares = [(f, r) | f <- [0 .. n - 1], r <- [0 .. n - 3]]
    counts = M.fromListWith (+)
      [(length ps, 1) | ps <- subsets n squares, not (matchable n False ps)]

-- Interval matching: process pawns by increasing right endpoint and use the
-- leftmost free origin. An exchange argument proves this greedy test exact.
-- Unlike the production BDD this never constructs or tests a Hall shadow.
greedyMatchingCounts :: Int -> [Integer]
greedyMatchingCounts n = [M.findWithDefault 0 (Nothing,p) final | p <- [0..n]]
  where
    intervals = sortOn snd [(max 0 (f-r), min (n-1) (f+r))
      | f <- [0..n-1], r <- [0..n-3]]
    final = foldl' step (M.singleton (Just (0 :: Int),0) 1) intervals
    step states (lo,hi) = M.foldlWithKey' add states states
      where
        allowed = foldl' setBit 0 [lo..hi]
        add dest (used,p) ways
          | p == n = dest
          | otherwise = M.insertWith (+) (next used,p+1) ways dest
        next Nothing = Nothing
        next (Just used) = case [i | i <- [0..n-1], testBit (allowed .&. complement used) i] of
          [] -> Nothing
          i:_ -> Just (setBit used i)

jointOracle :: Int -> Int -> Branch -> Exclusion -> PawnTable
jointOracle n limit branch exclusion = M.fromListWith (+)
  [ ((length ws, length bs, opposed ws bs), 1)
  | ws <- subsets limit squares
  , bs <- subsets limit [s | s <- squares, s `notElem` ws]
  , branchOK ws bs
  , not (requiresWhite exclusion) || not (matchable n False ws)
  , not (requiresBlack exclusion) || not (matchable n True bs)
  ]
  where
    squares = [(f, r) | f <- [0 .. n - 1], r <- [0 .. n - 3]]
    -- A White pawn below a Black pawn exists iff a consecutive opposed pair does.
    opposed ws bs = length
      [f | f <- [0 .. n - 1],
       or [r < s | (g, r) <- ws, (h, s) <- bs, g == f, h == f]]
    branchOK _ _ | branch == Ordinary = True
    branchOK ws bs = case branch of
      Target t -> (t, 2) `elem` ws
        && all (`notElem` (ws ++ bs)) [(t, 0), (t, 1)]
        && any (`elem` bs) [(t - 1, 2), (t + 1, 2)]
      Ordinary -> True

-- Executable checks for the storage hypotheses in ChessPawnBDD.lean.
-- This does not establish that a root denotes exactly the Hall predicate.
storedInvariant :: Int -> Diagram -> Bool
storedInvariant levels (Diagram root ns) = live root
  && IM.keys ns == [2 .. IM.size ns + 1]
  && M.size (M.fromList [(key, ()) | key <- IM.elems ns]) == IM.size ns
  && all valid (IM.toList ns)
  where
    live i = i == 0 || i == 1 || (i >= 2 && IM.member i ns)
    valid (i, Node level lo hi) = 0 <= level && level < levels && lo /= hi
      && all (child i level) [lo,hi]
    child i level j = live j && j < i && case IM.lookup j ns of
      Nothing -> j == 0 || j == 1
      Just (Node later _ _) -> level < later

checkStoredDiagram :: Int -> Bool -> IO ()
checkStoredDiagram n black = do
  let diagram@(Diagram _ ns) = failureDiagram n black
      levels = n * (n - 2)
      label = show (n,black)
  check ("stored BDD invariants " ++ label) (storedInvariant levels diagram)
  check ("stored BDD terminal traversal " ++ label)
    (and [follow diagram i level bit == i
      | i <- [0,1], level <- [0..levels-1], bit <- [False,True]])
  check ("stored BDD current and skipped variables " ++ label)
    (and [follow diagram i level False == lo && follow diagram i level True == hi
      && and [follow diagram i earlier bit == i
        | earlier <- [0..level-1], bit <- [False,True]]
      | (i, Node level lo hi) <- IM.toList ns])

checkNodeConstruction :: IO ()
checkNodeConstruction = do
  let ((firstId,reusedId,reducedId,parentId), built) = runState (do
        x <- node 2 0 1
        reused <- node 2 0 1
        reduced <- node 1 x x
        y <- node 1 x 1
        pure (x,reused,reduced,y)) emptyBuilder
  check "node allocation, reuse and equal-child reduction"
    (firstId == 2 && reusedId == firstId && reducedId == firstId
      && parentId == 3 && nextNode built == 4)
  check "node allocation preserves old entries and unique index"
    (IM.toList (nodes built) == [(2,Node 2 0 1),(3,Node 1 2 1)]
      && unique built == M.fromList [(Node 2 0 1,2),(Node 1 2 1,3)]
      && storedInvariant 3 (Diagram parentId (nodes built)))
  check "storage audit accepts an empty terminal diagram"
    (storedInvariant 3 (Diagram 0 IM.empty) && storedInvariant 3 (Diagram 1 IM.empty))
  check "storage audit rejects invalid references, cycles, order and reduction"
    (all (not . storedInvariant 3)
      [Diagram 2 IM.empty,
       Diagram 2 (IM.singleton 2 (Node 1 (-1) 1)),
       Diagram 2 (IM.singleton 2 (Node 1 2 1)),
       Diagram 2 (IM.singleton 2 (Node 1 3 1)),
       Diagram 3 (IM.fromList [(2,Node 0 0 1),(3,Node 1 2 1)]),
       Diagram 2 (IM.singleton 2 (Node 1 1 1)),
       Diagram 3 (IM.fromList [(2,Node 1 0 1),(3,Node 1 0 1)])])

evaluateRoot :: Int -> Builder -> Int -> Int -> Bool
evaluateRoot levels built root assignment =
  foldl' (\ref level -> follow diagram ref level (testBit assignment level)) root [0..levels-1] == 1
  where
    diagram = Diagram root (nodes built)

-- Exhaustive six-variable checks of the actual threshold and memoized union
-- code, independent of the tree constructors certified in Lean.
checkThresholds :: IO ()
checkThresholds = mapM_ checkCase
  [(vs,k) | vs <- subsets 6 [0..5], k <- [0..length vs+2]]
  where
    checkCase (vs,k) = do
      let (root,built) = runState (atLeast vs k) emptyBuilder
      check ("threshold semantics " ++ show (vs,k))
        (storedInvariant 6 (Diagram root (nodes built))
          && and [evaluateRoot 6 built root bits == (length (filter (testBit bits) vs) >= k)
            | bits <- [0..63]])

checkUnions :: IO ()
checkUnions = mapM_ checkCase [(l,r) | l <- cases, r <- cases]
  where
    cases = [([],0),([],1),([0],1),([5],1),([0,2,5],1),([0,2,5],2),
      ([1,2,5],2),([0..5],3),([0..5],6),([0..5],7)]
    checkCase ((lv,lk),(rv,rk)) = do
      let ((l,r,result,repeated,reversed,stable),built) = runState (do
            leftRef <- atLeast lv lk
            rightRef <- atLeast rv rk
            unionRef <- union leftRef rightRef
            before <- gets nextNode
            repeatedRef <- union leftRef rightRef
            reversedRef <- union rightRef leftRef
            after <- gets nextNode
            pure (leftRef,rightRef,unionRef,repeatedRef,reversedRef,before == after)) emptyBuilder
          value = evaluateRoot 6 built
      check ("union, reuse and cache semantics " ++ show ((lv,lk),(rv,rk)))
        (storedInvariant 6 (Diagram result (nodes built)) && stable
          && repeated == result && reversed == result
          && and [value result bits == (value l bits || value r bits) | bits <- [0..63]]
          && and [a <= b && and [value out bits == (value a bits || value b bits)
               | bits <- [0..63]] | ((a,b),out) <- M.toList (unions built)])

checkCacheGrowth :: IO ()
checkCacheGrowth = do
  let ((left,right,root),before) = runState (do
        l <- atLeast [0,2,5] 2
        r <- atLeast [1,3,4] 2
        out <- union l r
        pure (l,r,out)) emptyBuilder
      ((repeated,reversed),after) = runState (do
        _ <- atLeast [0..5] 4
        again <- union left right
        swapped <- union right left
        pure (again,swapped)) before
      live built i = i >= 0 && i < nextNode built
      cacheOK built = and [a <= b && all (live built) [a,b,out]
        && and [evaluateRoot 6 built out bits ==
          (evaluateRoot 6 built a bits || evaluateRoot 6 built b bits) | bits <- [0..63]]
        | ((a,b),out) <- M.toList (unions built)]
  check "cache remains live and correct after additional allocation"
    (not (M.null (unions before)) && nextNode after > nextNode before
      && all (\(i,key) -> IM.lookup i (nodes after) == Just key) (IM.toList (nodes before))
      && unions before == unions after && repeated == root && reversed == root
      && cacheOK before && cacheOK after)

checkPrefixPruning :: IO ()
checkPrefixPruning = do
  let (root,built) = runState (do
        a <- atLeast [0,2,5] 2
        b <- atLeast [1,3,4] 2
        union a b) emptyBuilder
      diagram = Diagram root (nodes built)
      prefixes = [(k,bits) | k <- [0..6], bits <- [0..2^k-1]]
      residual k bits = foldl' (\ref level -> follow diagram ref level (testBit bits level))
        root [0..k-1]
      completions k bits = [bits + 2^k * suffix | suffix <- [0..2^(6-k)-1]]
      raw desired k bits = length [assignment | assignment <- completions k bits,
        evaluateRoot 6 built root assignment == desired]
      pruned desired k bits =
        let out = residual k bits
        in if out < 2 && (out == 1) /= desired then 0 else raw desired k bits
  check "prefix audit exercises both terminal polarities before the last variable"
    (all (\terminalId -> any (\(k,bits) -> k < 6 && residual k bits == terminalId) prefixes) [0,1])
  check "false failures and true survivors prune no accepted completions"
    (and [pruned desired k bits == raw desired k bits
      | desired <- [False,True], (k,bits) <- prefixes])
  check "terminal residual is constant on every suffix"
    (and [all (\assignment -> evaluateRoot 6 built root assignment == (out == 1))
             (completions k bits)
      | (k,bits) <- prefixes, let out = residual k bits, out < 2])

checkObstructionEnumeration :: Int -> Bool -> IO ()
checkObstructionEnumeration n black =
  check ("interval enumeration versus origin-set definition " ++ show (n,black))
    (sort (obstructions n black) == sort expected)
  where
    expected = [(shadow,length interval+1)
      | a <- [0..n-1], b <- [a..n-1], let interval = [a..b], length interval < n,
        let shadow = [f*(n-2)+r | f <- [0..n-1], r <- [0..n-3],
              let origins = [i | i <- [0..n-1], abs (i-f) <= if black then n-3-r else r],
              all (`elem` interval) origins],
        length shadow > length interval]

runTests :: IO ()
runTests = do
  checkNodeConstruction
  checkThresholds
  checkUnions
  checkCacheGrowth
  checkPrefixPruning
  mapM_ (uncurry checkObstructionEnumeration) [(n,black) | n <- [3..8], black <- [False,True]]
  mapM_ (uncurry checkStoredDiagram) [(n,black) | n <- [3..8], black <- [False,True]]
  check "8x8 has 22 nontrivial intervals" (length (obstructions 8 False) == 22)
  mapM_ (\n -> check ("one-color matching oracle n=" ++ show n)
    (oneColorExclusions n == oneColorOracle n)) [3 .. 5]
  mapM_ (\(n, expected) -> check ("McDonagh total n=" ++ show n)
    (sum (oneColorExclusions n) == expected))
    [(3, 0), (4, 18), (5, 550), (6, 16398), (7, 541782)]
  check "8x8 BDD versus independent greedy matching"
    (oneColorExclusions 8 == greedyMatchingCounts 8)
  check "8x8 coefficient regression (not the upstream off-by-one total)"
    (oneColorExclusions 8 == [0,0,0,2,118,3524,73298,1254532,18886150])
  let overlap = [(1,0),(2,0),(3,0),(2,1),(4,0),(5,0),(6,0),(5,1)]
      diagram@(Diagram root _) = failureDiagram 8 False
      terminal = foldl' (\nodeId square -> follow diagram nodeId square
        (square `divMod` 6 `elem` overlap)) root [0..47]
  check "duplicated McDonagh intersection is a genuine exclusion"
    (not (matchable 8 False overlap) && terminal == 1)
  mapM_ (\n -> do
    check ("greedy versus BDD n=" ++ show n)
      (oneColorExclusions n == greedyMatchingCounts n)
    check ("physical coefficient partition n=" ++ show n)
      (and [0 <= u && u <= choose (n*(n-2)) p
        | (p,u) <- zip [0..] (oneColorExclusions n)])) [3..8]
  print ("8x8 coefficients", oneColorExclusions 8, greedyMatchingCounts 8)
  mapM_ (\ex -> check ("joint independent matching oracle " ++ show ex)
    (jointTable 4 4 Ordinary ex == jointOracle 4 4 Ordinary ex))
    [Unrestricted, WhiteFailure, BlackFailure, BothFailures]
  mapM_ (\ex -> check ("square DP versus file DP " ++ show ex)
    (jointTable 5 5 Ordinary ex == jointTableByFiles 5 5 Ordinary ex))
    [Unrestricted, WhiteFailure, BlackFailure, BothFailures]
  mapM_ (\t -> mapM_ (\ex -> check ("EP oracle " ++ show (t, ex))
    (jointTable 5 3 (Target t) ex == jointOracle 5 3 (Target t) ex))
    [Unrestricted, WhiteFailure, BlackFailure, BothFailures]) [0, 1, 2]
  mapM_ (\t -> mapM_ (\ex -> check ("EP file reflection " ++ show (t,ex))
    (jointTable 5 3 (Target t) ex == jointTable 5 3 (Target (4-t)) ex))
    [Unrestricted, WhiteFailure, BlackFailure, BothFailures]) [0,1]
  let tables = exclusionTables 4 4 Ordinary
      survivors = subtractExclusions tables
      (base, ew, eb, both) = tables
  check "overlap is nonzero" (sum both > 0)
  check "two-color subtraction is bounded" (all (>= 0) survivors
    && all (\(k, v) -> v <= M.findWithDefault 0 k base) (M.toList survivors))
  check "symmetric ordinary branches" (ew == swapColors eb)
  check "linear weighting commutes with subtraction"
    (weight survivors == weight base - weight ew - weight eb + weight both)
  putStrLn "Pawn exclusion tests passed."
  where
    swapColors = M.fromList . map (\((w, b, o), v) -> ((b, w, o), v)) . M.toList
    weight = M.foldlWithKey' (\a (w, b, o) v -> a + v * toInteger (1 + w + 3*b + 7*o)) 0
    choose n k = product [toInteger (n-k+1)..toInteger n] `div` product [1..toInteger k]

main :: IO ()
main = runTests
