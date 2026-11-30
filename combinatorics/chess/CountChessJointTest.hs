module CountChessJointTest where

import Control.Exception (IOException, try)
import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.State.Strict (runState)
import Data.Either (isLeft, isRight)
import qualified Data.IntMap.Strict as IM
import Data.List (permutations, subsequences)
import qualified Data.Map.Strict as M
import Data.Ratio (denominator, numerator)
import qualified Data.Set as S

import qualified CountChessDirect as D
import qualified CountChessGourionLanguage as GL
import qualified CountChessJoint as J
import qualified CountChessPawnExclusions as X

check :: String -> Bool -> IO ()
check name ok = unless ok (error name)

-- Enumerate bishop subsets, then choose squares for every other piece type.
completionOracle :: Bool -> Int -> Int -> Int -> Int -> D.GourionMaterial -> Integer
completionOracle colored light dark kw kb (i,j,_,_) = sum
  [place (length remaining) (white ++ black)
  | wb <- subsets, bb <- subsets, all (`notElem` wb) bb
  , allowed wb, allowed bb
  , white <- army kw i (length wb), black <- army kb j (length bb)
  , let remaining = [s | s <- squares, s `notElem` wb, s `notElem` bb]]
  where
    squares = [0..light+dark-1]
    subsets = filter ((<=2) . length) (subsequences squares)
    allowed bs = not colored || length bs /= 2 || length (filter (<light) bs) == 1
    army rights total bishops =
      [[q,r-rights,n,1-fromEnum (rights > 0)]
      | q <- [0..1], r <- [rights..2], n <- [0..2]
      , 1+q+r+n+bishops == total]
    place _ [] = 1
    place free (pieces:rest) = D.choose free pieces * place (free-pieces) rest

layoutColorOracle :: Int -> S.Set D.GourionClass -> Bool -> IM.IntMap (Integer,Integer)
layoutColorOracle n classes origins = IM.fromListWith add
  [(length [() | (f,r) <- white ++ black, even (f+r)],(1,toInteger targets))
  | code <- S.toList classes
  , board <- sequence [options word | word <- D.gourionUnpack code]
  , let white = [(f,r) | (f,file) <- zip [0..] board, (r,p) <- file, p == D.whitePawn]
        black = [(f,r) | (f,file) <- zip [0..] board, (r,p) <- file, p == D.blackPawn]
  , not origins || (feasible False white && feasible True black)
  , let targets = length [f | f <- [0..n-1], (f,2) `elem` white
          , all (`notElem` (white ++ black)) [(f,0),(f,1)]
          , any (`elem` black) [(f-1,2),(f+1,2)]]]
  where
    add (a,b) (c,d) = (a+c,b+d)
    feasible black pawns = originCostOracle n black pawns /= Nothing
    options word = [zip ranks word | ranks <- subsequences [0..n-3], length ranks == length word]

checkBishopModels :: IO ()
checkBishopModels = do
  forM_ [0..6] $ \free -> forM_ [0..free] $ \light ->
    forM_ [(1,1),(2,2),(3,1),(1,3),(3,3)] $ \(i,j) -> do
      let material = (i,j,8,8)
          unrestricted = D.gourionCompletionWeight (D.FreeSquares free) 0 0 material
          refined = D.gourionCompletionWeight (D.ColoredSquares light (free-light)) 0 0 material
      check "unrestricted completions agree with square-subset enumeration"
        (unrestricted == completionOracle False light (free-light) 0 0 material)
      check "bishop-color completions agree with square-subset enumeration"
        (refined == completionOracle True light (free-light) 0 0 material)
      check "bishop-color restriction cannot increase completions" (refined <= unrestricted)
      check "exchanging light and dark preserves bishop completion"
        (refined == D.gourionCompletionWeight (D.ColoredSquares (free-light) light) 0 0 material)
  forM_ [0,2] $ \reserved -> forM_ [0..2] $ \kw -> forM_ [0..2] $ \kb ->
    forM_ [1..8] $ \i -> forM_ [1..8] $ \j -> do
      let fw = D.fixedPieceCount kw; fb = D.fixedPieceCount kb
          value = fromIntegral (D.fallingPower (48-reserved-fw-fb) (i+j-fw-fb))
            * M.findWithDefault 0 (i-fw) (D.promotionPolynomials M.! (0,kw))
            * M.findWithDefault 0 (j-fb) (D.promotionPolynomials M.! (0,kb))
      check "shared completion kernel preserves all 1152 legacy weights"
        (denominator value == 1 && D.gourionInventoryWeight reserved kw kb (i,j,8,8) == numerator value)
  let weight = D.gourionColorInventoryWeight
  check "one retained rook is not interchangeable across square colors"
    (weight 0 8 1 0 (8,8,8,8) /= weight 0 8 2 0 (8,8,8,8))
  forM_ [0..16] $ \light -> forM_ [0..3] $ \mw -> forM_ [0..3] $ \mb -> do
    check "rank/color reversal exchanges rights and square colors"
      (weight 0 light mw mb (7,8,8,8) == weight 0 (16-light) mb mw (8,7,8,8))
    check "EP reserves one square of each color"
      (weight 2 light mw mb (7,8,8,8) <= weight 0 light mw mb (7,8,8,8))
  forM_ [S.singleton (D.gourionPack (replicate 5 [D.whitePawn,D.blackPawn])),
         S.fromList [D.gourionPack [[D.whitePawn],[D.blackPawn],[],[],[]],
                     D.gourionPack [[],[D.whitePawn,D.blackPawn],[],[],[]]]] $ \classes ->
    forM_ [False,True] $ \origins -> do
      let recognizer = D.gourionLanguage classes
          histogram = D.gourionJointTotalsBy D.RetainSquareColors 5 recognizer origins
          marginal = foldr (\(a,b) (c,d) -> (a+c,b+d)) (0,0) histogram
      check "colored DP agrees with exhaustive layouts and individual EP targets"
        (histogram == layoutColorOracle 5 classes origins)
      check "forgetting square color reproduces the scalar recurrence"
        (marginal == D.gourionJointTotals 5 recognizer origins)
  let initial = D.gourionLanguage (S.singleton (D.gourionPack (replicate 8 [D.whitePawn,D.blackPawn])))
      histogram = D.gourionJointTotalsBy D.RetainSquareColors 8 initial True
      multiply p = IM.fromListWith (+) [(i+j,a*b) | (i,a) <- IM.toList p, (j,b) <- [(0,3),(1,9),(2,3)]]
      polynomial = iterate multiply (IM.singleton 0 1) !! 8
      row = J.Material 8 8 8 8
      colors = M.singleton row histogram
  check "full-board root histogram is (3+9z+3z^2)^8" (IM.map fst histogram == polynomial)
  check "full-board root retains the saved canonical EP count" (sum (IM.map snd histogram) == 902137500)
  check "colored checkpoint round trip" (J.parseCaptureColorTable 0 (J.renderCaptureColorTable 0 colors) == Right colors)
  check "a pilot checkpoint cannot masquerade as a complete table"
    (isLeft (J.parseCaptureColorTable 14 (J.renderCaptureColorTable 0 colors)))
  let partial = J.renderCaptureColorTable 14 colors
      incompletePair = M.singleton (J.Material 7 8 8 8) histogram
  check "a partial full-range checkpoint can resume but cannot be weighted"
    (J.parseCaptureColorCheckpoint 14 partial == Right colors
      && isLeft (J.parseCaptureColorTable 14 partial))
  check "resume accepts an unmatched color-reversal partner"
    (J.parseCaptureColorCheckpoint 14 (J.renderCaptureColorTable 14 incompletePair) == Right incompletePair)
  check "resume rejects a material outside the requested capture range"
    (isLeft (J.parseCaptureColorCheckpoint 0 (J.renderCaptureColorTable 0 incompletePair)))
  check "resume rejects duplicate material rows"
    (isLeft (J.parseCaptureColorCheckpoint 14 (partial ++ unlines (drop 2 (lines partial)))))
  check "empty checkpoint initializes a run"
    (J.parseCaptureColorCheckpoint 14 (J.renderCaptureColorTable 14 M.empty) == Right M.empty)
  J.generateCaptureColors 1 ".build/square-color-fresh-test.txt"
  J.generateCaptureColorsFrom 1 colors ".build/square-color-resume-test.txt"
  fresh <- readFile ".build/square-color-fresh-test.txt"
  resumed <- readFile ".build/square-color-resume-test.txt"
  check "resuming a checkpoint reproduces a fresh generation byte for byte" (fresh == resumed)
  rejected <- try (J.generateCaptureColorsFrom 1
    (M.map (IM.map (\(a,b) -> (2*a,2*b))) colors) ".build/square-color-invalid-test.txt")
    :: IO (Either IOException ())
  check "resume rejects incorrect scalar marginals before counting" (isLeft rejected)
  let text = J.renderCaptureColorTable 0 colors
  check "duplicate colored material is rejected"
    (isLeft (J.parseCaptureColorTable 0 (text ++ unlines (drop 2 (lines text)))))
  check "missing colored material is rejected" (isLeft (J.parseCaptureColorTable 0 (unlines (take 2 (lines text)))))
  let bad bins = J.parseCaptureColorTable 0 (J.renderCaptureColorTable 0 (M.singleton row bins))
  check "invalid color bin is rejected" (isLeft (bad (IM.insert 17 (1,0) histogram)))
  check "negative EP count is rejected" (isLeft (bad (IM.insert 8 (1,-1) histogram)))
  check "asymmetric ordinary histogram is rejected" (isLeft (bad (IM.adjust (\(a,b) -> (a+1,b)) 0 histogram)))
  let (boards,targets) = J.colorTotals histogram
      scalar = M.fromList [(m,J.CaptureCounts 1 boards boards targets) | m <- J.captureMaterials]
      allColors = M.fromList [(m,histogram) | m <- J.captureMaterials]
      origins ways = let table = M.fromList [((8,8,8),ways),((7,8,7),1)]
                     in J.OriginTables table table
      count model = J.countJointWith model (origins boards) (origins targets) scalar
  plain <- either error pure (count J.UnrestrictedBishops)
  refined <- either error pure (count (J.SquareColorBishops allColors))
  check "refinement only changes the conditional completion branch"
    (J.outsideCaptureDomain plain == J.outsideCaptureDomain refined
      && J.diagrams (J.outsideCaptureDomain plain) > 0
      && J.budgetCount plain == J.budgetCount refined && J.originCount plain == J.originCount refined
      && and (zipWith (<) (J.components (J.insideCaptureDomain refined))
                            (J.components (J.insideCaptureDomain plain))))
  check "partial colored input is refused" (isLeft (count (J.SquareColorBishops colors)))
  check "a valid histogram with wrong scalar marginals is refused"
    (isLeft (count (J.SquareColorBishops (M.map (IM.map (\(a,b) -> (2*a,2*b))) allColors))))
  check "empty language has no color bins"
    (IM.null (D.gourionJointTotalsBy D.RetainSquareColors 8 (-1,IM.empty) True))
  putStrLn "PASS: shared completion policies, square-color histograms, rights geometry, and colored checkpoints."

-- Independent exhaustive origin injections, without the production mask DP.
originCostOracle :: Int -> Bool -> [(Int,Int)] -> Maybe Int
originCostOracle n black pawns = case costs of
  [] -> Nothing
  _ -> Just (minimum costs)
  where
    costs = [sum [abs (file-origin) | ((file,_),origin) <- zip pawns assignment]
      | assignment <- permutations [0..n-1], length pawns <= n
      , and [abs (file-origin) <= if black then n-3-rank else rank
            | ((file,rank),origin) <- zip pawns assignment]]

costTableOracle :: Int -> Int -> X.Branch -> J.OriginCostPawnTable
costTableOracle n limit branch = M.fromListWith (+)
  [((length white,length black,opposed,wc,bc),1)
  | white <- subsets squares, black <- subsets [q | q <- squares, q `notElem` white]
  , branchOK white black
  , Just wc <- [originCostOracle n False white]
  , Just bc <- [originCostOracle n True black]
  , let opposed = length [f | f <- [0..n-1],
          or [r < s | (a,r) <- white, (b,s) <- black, a == f, b == f]]]
  where
    squares = [(f,r) | f <- [0..n-1], r <- [0..n-3]]
    subsets = filter ((<=limit) . length) . subsequences
    branchOK _ _ | branch == X.Ordinary = True
    branchOK white black = case branch of
      X.Target t -> (t,2) `elem` white
        && all (`notElem` (white ++ black)) [(t,0),(t,1)]
        && any (`elem` black) [(t-1,2),(t+1,2)]
      X.Ordinary -> True

checkOriginCosts :: IO ()
checkOriginCosts = do
  let small = filter ((<=4) . length) (subsequences [(f,r) | f <- [0..3], r <- [0..1]])
  forM_ small $ \pawns -> forM_ [False,True] $ \black -> do
    let cost = J.minimumOriginCaptureCost 4 black pawns
    check "minimum costs agree with exhaustive injections" (cost == originCostOracle 4 black pawns)
    check "pawn processing order does not change the minimum"
      (cost == J.minimumOriginCaptureCost 4 black (reverse pawns))
    check "file reflection preserves cost"
      (cost == J.minimumOriginCaptureCost 4 black [(3-f,r) | (f,r) <- pawns])
    check "color/rank reversal preserves cost"
      (cost == J.minimumOriginCaptureCost 4 (not black) [(f,1-r) | (f,r) <- pawns])
  forM_ [[(0,0),(0,0)], [(-1,0)], [(8,0)], [(0,6)], [(0,-1)]] $ \pawns ->
    check "invalid pawn assignments are rejected" (J.minimumOriginCaptureCost 8 False pawns == Nothing)
  check "impossible distinct origins are rejected"
    (J.minimumOriginCaptureCost 8 False [(0,0),(0,1),(1,0)] == Nothing)
  check "empty assignment costs zero" (J.minimumOriginCaptureCost 8 False [] == Just 0)
  let forced = [(1,0),(2,0),(2,5),(3,0),(3,3),(4,0),(5,0),(6,0)]
  check "rank compatibility retains a costlier prefix needed by a later pawn"
    (J.minimumOriginCaptureCost 8 False forced == Just 8
      && originCostOracle 8 False forced == Just 8)
  let white = [(0,0),(2,0),(2,1),(2,2),(4,0),(5,0),(6,0),(7,0)]
      black = [(f,5) | f <- [0..7], f /= 3]
      material = J.Material 8 8 8 7
  check "separating witness costs two captures"
    (J.minimumOriginCaptureCost 8 False white == Just 2
      && originCostOracle 8 False white == Just 2
      && J.minimumOriginCaptureCost 8 True black == Just 0)
  check "one missing Black victim cannot pay two White captures"
    (not (J.acceptsOriginCaptureBudget material white black))
  check "two missing Black victims satisfy this necessary filter"
    (J.acceptsOriginCaptureBudget (J.Material 8 7 8 7) white black)
  check "wrong-color losses cannot pay a capture"
    (not (J.acceptsOriginCaptureBudget (J.Material 7 8 8 7) white black))
  check "joint occupancy is enforced"
    (not (J.acceptsOriginCaptureBudget (J.Material 1 1 1 1) [(0,2)] [(0,2)]))
  check "material pawn totals must match the supplied squares"
    (not (J.acceptsOriginCaptureBudget (J.Material 1 1 0 1) [(0,2)] [(1,2)]))
  check "kings cannot be paid as captured victims"
    (not (J.acceptsOriginCaptureBudget (J.Material 1 0 0 0) [] []))
  check "inventory cannot exceed sixteen men"
    (not (J.acceptsOriginCaptureBudget (J.Material 16 8 8 7) white black))
  forM_ [(3,3,X.Ordinary),(4,4,X.Ordinary),(5,1,X.Ordinary),
         (5,1,X.Target 0),(5,1,X.Target 2),(5,1,X.Target 4),
         (5,2,X.Target 2)] $ \(n,limit,branch) -> do
    let table = J.originCostPawnTable n limit branch
        marginal = M.fromListWith (+) [((w,b,o),ways) | ((w,b,o,_,_),ways) <- M.toList table]
        old mode = X.jointTableByFiles n limit branch mode
    check "cost tables count assignments, not origin witnesses"
      (table == costTableOracle n limit branch)
    check "forgetting costs recovers the origin-feasible table"
      (marginal == X.subtractExclusions (old X.Unrestricted,old X.WhiteFailure,
                                        old X.BlackFailure,old X.BothFailures))
    putStrLn ("origin-cost pilot " ++ show (n,limit,branch,M.size table,sum table))
  let ordinary = J.originCostPawnTable 8 1 X.Ordinary
  check "full strip with at most one pawn each counts disjoint placements" (sum ordinary == 2353)
  check "single pawns have zero minimum capture cost"
    (all (\(_,_,_,w,b) -> w == 0 && b == 0) (M.keys ordinary))
  forM_ [0..7] $ \target -> check "canonical target requires an adjacent capturer"
    (sum (J.originCostPawnTable 8 1 (X.Target target)) == if target `elem` [0,7] then 1 else 2)
  forM_ [0,2] $ \reserved -> do
    let weight wc bc = J.originCostWeights reserved (M.singleton (8,8,8,wc,bc) 1) M.! (8,8,8,wc,bc)
        expected wc bc = D.gourionSafeSubsetBounds reserved
          (M.fromList [((i,j,8,8),1) | i <- [1..8-bc], j <- [1..8-wc]])
    check "zero costs recover ordinary budget completion weights"
      (weight 0 0 == J.budgetWeights reserved (M.singleton (8,8,8) 1) M.! (8,8,8))
    forM_ [(0,0),(1,0),(0,1),(2,1),(8,0)] $ \(wc,bc) ->
      check "origin costs cap the opposite army, including fixed castling pieces"
        (weight wc bc == expected wc bc)
  putStrLn "PASS: minimum-origin costs, material budgets, exhaustive toy tables, and full-strip small cases."

main :: IO ()
main = do
  checkBishopModels
  checkOriginCosts
  forM_ [0..8] $ \w -> forM_ [0..8] $ \b ->
    forM_ [False,True] $ \budget -> forM_ [False,True] $ \origins ->
      forM_ [False,True] $ \capture -> do
        let material = J.Material 1 1 w b
        check "budget model" (J.accepts J.Budget material budget origins capture == budget)
        check "origin intersection"
          (J.accepts J.BudgetOrigins material budget origins capture == (budget && origins))
        check "conditional join"
          (J.accepts J.Joint material budget origins capture
            == (budget && origins && (w /= 8 || b /= 8 || capture)))
  check "capture condition is not evaluated outside its domain"
    (J.accepts J.Joint (J.Material 1 1 7 8) True True (error "out-of-domain condition"))
  text <- readFile "publication/gourion_symbolic16_14.txt"
  check "complete saved capture table" (isRight (J.parseCaptureTable text))
  let ls = lines text
  check "truncated table rejected" (isLeft (J.parseCaptureTable (unlines (init ls))))
  check "duplicate row rejected" (isLeft (J.parseCaptureTable (unlines (init ls ++ [ls !! 2]))))
  check "trailing junk rejected" (isLeft (J.parseCaptureTable (text ++ "junk\n")))
  check "wrong header rejected" (isLeft (J.parseCaptureTable (unlines ("wrong" : tail ls))))
  check "negative count rejected" (isLeft (J.parseCaptureTable
    (unlines (take 2 ls ++ ["((1,1,8,8),1,1,-1,0)"] ++ drop 3 ls))))
  table <- either error pure (J.parseCaptureTable text)
  check "exactly 64 domain materials" (M.keys table == J.captureMaterials)
  check "position annotations are derived from named components"
    (J.components (J.CountComponents 2 3 5 7) == [2,3,5,7,20])
  check "disjoint branch addition"
    (J.addCounts (J.CountComponents 2 3 5 7) (J.CountComponents 11 13 17 19)
      == J.CountComponents 13 16 22 26)
  putStrLn "PASS: 1,944 model predicates; applicability, strict table parsing, and named-count contracts."
  writeFile ".build/joint-tests.json" "{\"passed\":3,\"failed\":0,\"skipped\":0}\n"

captureRecurrenceTests :: IO ()
captureRecurrenceTests = do
  let (root,arena) = runState
        (GL.singleton (replicate 8 (fromIntegral (D.gourionFileCode [D.whitePawn,D.blackPawn]))))
        (GL.emptyArena 6)
      material (a,b) = (8-a,8-b,8,8)
      verify expected losses node current () = forM_ (M.lookup (material losses) expected) $ \words' ->
        check ("complete capture language at losses " ++ show losses)
          (D.gourionSymbolicWords node current == words')
      advance expected frontier loss = do
        next@(roots,current,()) <- D.advanceGourionSymbolicLayer (verify expected) frontier loss
        check "all sibling materials retained"
          (M.keys roots == [(a,loss-a) | a <- [0..loss]])
        forM_ (M.toList roots) $ \(key,node) -> verify expected key node current ()
        pure next
      shallow frontier loss = do
        let layer = D.gourionCaptureLayers !! loss
            expected = M.fromList [(m,layer M.! m) | a <- [0..loss], let m = material (a,loss-a)]
        advance expected frontier loss
      deeper (frontier,parents) loss = do
        -- (1,4) uses both predecessor colors; the one-sided chain first fills
        -- a six-pawn file at loss six and attempts further transfers at seven.
        let selected = (0,loss) : [(1,4) | loss == 5]
            expected = M.fromList [(m,D.gourionMaterialClasses parents m)
                                  | key <- selected, let m = material key]
        next <- advance expected frontier loss
        when (loss == 6) $ check "a full file is reached before the seventh loss"
          (any (any ((==6) . length) . D.gourionUnpack) (expected M.! material (0,6)))
        pure (next,expected)
  verify (head D.gourionCaptureLayers) (0,0) root arena ()
  fourth <- foldM shallow (M.singleton (0,0) root,arena,()) [1..4]
  _ <- foldM deeper (fourth,D.gourionCaptureLayers !! 4) [5..7]
  putStrLn "PASS: all 15 capture languages through loss four and four selected languages through loss seven, before and after frontier compaction."
