module CountChessGourionLanguageTest where

import Control.Monad (foldM, forM_, unless)
import Control.Monad.State.Strict (get, runState)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', subsequences)
import qualified Data.Set as S

import qualified CountChessGourionLanguage as GL

type Nodes = IM.IntMap [(Int,Int)]
type Language = S.Set [Int]

check :: String -> Bool -> IO ()
check label ok = unless ok (error label)

encode :: [Int] -> Int
encode = foldl' (\value color -> 2*value+color) 1

wordsUpTo :: Int -> [[Int]]
wordsUpTo cap = concat [sequence (replicate n [0,1]) | n <- [0..cap]]

build :: S.Set [[Int]] -> (Int,GL.Arena)
build classes = runState (foldM add (-1) (S.toList classes)) (GL.emptyArena 6)
  where
    add root files = GL.singleton (map encode files) >>= GL.union root

paths :: Int -> Nodes -> Language
paths root table = S.fromList (walk root)
  where
    walk (-1) = []
    walk 0 = [[]]
    walk node = [label:rest | (label,child) <- table IM.! node, rest <- walk child]

-- Fixed depth bounds this traversal even if a malformed graph has a cycle.
valid :: Int -> Int -> Nodes -> Bool
valid _ (-1) _ = True
valid depth 0 _ = depth == 0
valid depth root table
  | depth <= 0 = False
  | otherwise = case IM.lookup root table of
      Nothing -> False
      Just edges -> not (null edges)
        && and (zipWith (<) (map fst edges) (drop 1 (map fst edges)))
        && all (\(_,child) -> child >= 0 && child < root && valid (depth-1) child table) edges

checkLanguage :: String -> Int -> Language -> Int -> GL.Arena -> IO ()
checkLanguage label depth expected root arena = do
  let table = GL.freeze root arena
      weight value = fromIntegral (value `mod` 4)
  check (label ++ ": shape") (valid depth root table)
  check (label ++ ": language") (paths root table == expected)
  check (label ++ ": count") (GL.measure (const 1) root arena == fromIntegral (S.size expected))
  check (label ++ ": weight") (GL.measure weight root arena
    == sum [product (map weight word) | word <- S.toList expected])

-- Enumerate square contents independently of residual-word expansion.
squareOracle :: Int -> [[Int]] -> Language
squareOracle ranks files = S.fromList (map concat (sequence (map oneFile files)))
  where
    oneFile word = [squares | squares <- sequence (replicate ranks [0,1,2]),
      map (subtract 1) (filter (/=0) squares) == word]

checkExpansion :: String -> Int -> Int -> S.Set [[Int]] -> IO ()
checkExpansion label ranks files classes = do
  let (root,arena) = build classes
      (expanded,table) = GL.squareChoices ranks root (GL.freeze root arena)
      expected = S.unions (map (squareOracle ranks) (S.toList classes))
  check (label ++ ": shape") (valid (ranks*files) expanded table)
  check (label ++ ": language") (paths expanded table == expected)
  let choose n k = if k > n then 0 else product [toInteger (n-k+1)..toInteger n]
        `div` product [1..toInteger k]
  check (label ++ ": binomial weight")
    (GL.measure (choose ranks . GL.wordLength) root arena == fromIntegral (S.size expected))

captureOracle :: Int -> Int -> [[Int]] -> S.Set [[Int]]
captureOracle cap color files = S.fromList
  [take boundary files ++ [a,b] ++ drop (boundary+2) files
  | boundary <- [0..length files-2],
    let left = files !! boundary; right = files !! (boundary+1),
    (a,b) <- move left right ++ [(v,u) | (u,v) <- move right left]]
  where
    move left right =
      [(take k left ++ drop (k+1) left, take j right ++ [color] ++ drop j right)
      | (k,pawn) <- zip [0..] left, pawn == color, length right < cap,
        j <- [0..length right]]

checkDeepUnion :: IO ()
checkDeepUnion = do
  let prefixes = sequence (replicate 4 [[],[0],[1]])
      family divisor suffix = S.fromList
        [files ++ suffix | files <- prefixes, sum (map encode files) `mod` divisor /= 0]
      a = family 3 [[],[0],[1],[]]
      b = family 4 [[0],[0],[],[]]
      c = S.union (family 5 [[],[0],[1],[]]) (family 2 [[1],[],[1],[]])
      addFamily = foldM (\r files -> GL.singleton (map encode files) >>= GL.union r)
        (-1) . S.toList
      action = do
        x <- addFamily a
        y <- addFamily b
        z <- addFamily c
        start <- get
        xy <- GL.union x y
        afterPair <- get
        xyz <- GL.union xy z
        yz <- GL.union y z
        associatedRoot <- GL.union x yz
        reversedRoot <- GL.union z xy
        beforeRepeats <- get
        pairAgain <- GL.union y x
        tripleAgain <- GL.union pairAgain z
        end <- get
        pure (x,y,z,start,xy,afterPair,xyz,associatedRoot,reversedRoot,beforeRepeats,pairAgain,tripleAgain,end)
      ((ra,rb,rc,before,ab,merged,abc,associated,reversed,primed,abAgain,abcAgain,final),arena)
        = runState action (GL.emptyArena 6)
      abWords = S.map (map encode) (S.union a b)
      abcWords = S.map (map encode) (S.unions [a,b,c])
  check "deep recursive union actually allocates" (GL.nodeCount merged > GL.nodeCount before)
  checkLanguage "deep binary union" 8 abWords ab arena
  forM_ [abc,associated,reversed,abcAgain] $ \root ->
    checkLanguage "deep shared-suffix union" 8 abcWords root arena
  check "deep normalized cache reuses roots" (abAgain == ab && abcAgain == abc)
  check "deep repeated unions do not allocate" (GL.nodeCount final == GL.nodeCount primed)
  forM_ [ra,rb,rc] $ \root ->
    check "deep union preserves input graph" (GL.freeze root before == GL.freeze root arena)
  forM_ [(-1,-1),(-1,0),(0,-1),(0,0)] $ \(left,right) -> do
    let (root,terminalArena) = runState (GL.union left right) (GL.emptyArena 6)
        expected = if left == -1 && right == -1 then S.empty else S.singleton []
    checkLanguage "terminal union" 0 expected root terminalArena
    check "terminal union does not allocate" (GL.nodeCount terminalArena == 0)

checkArenaReuse :: IO ()
checkArenaReuse = do
  let left = [[0],[1],[0,1]]
      right = [[1],[1],[0,1]]
      classes = S.fromList [left,right]
      expected = S.map (map encode) classes
      captured color = S.map (map encode)
        (S.unions [captureOracle 6 color files | files <- S.toList classes])
      setup = do
        -- Unreachable earlier nodes force live IDs to change during compaction.
        _ <- GL.singleton (map encode [[1,1,1],[],[]])
        ra <- GL.singleton (map encode left)
        rb <- GL.singleton (map encode right)
        u <- GL.union ra rb
        cw <- GL.capture 0 u
        cb <- GL.capture 1 u
        pure (ra,rb,u,cw,cb)
      ((a,b,joined,white,black),primed) = runState setup (GL.emptyArena 6)
      action = do
        r <- GL.singleton (map encode left)
        u <- GL.union b a
        cw <- GL.capture 0 joined
        cb <- GL.capture 1 joined
        before <- get
        _ <- GL.singleton (map encode [replicate 6 1,replicate 6 0,[]])
        after <- get
        u' <- GL.union a b
        cw' <- GL.capture 0 joined
        cb' <- GL.capture 1 joined
        pure (r,u,cw,cb,before,after,u',cw',cb')
      ((repeated,reversed,whiteAgain,blackAgain,reused,grown,joinedAgain,whiteAfter,blackAfter),final)
        = runState action primed
      roots = [a,b,joined,white,black]
  check "intern and operation results reuse roots"
    ((repeated,reversed,whiteAgain,blackAgain) == (a,joined,white,black))
  check "repeated operations allocate no nodes" (GL.nodeCount reused == GL.nodeCount primed)
  check "growth test really allocates" (GL.nodeCount grown > GL.nodeCount reused)
  check "cached results survive allocation"
    ((joinedAgain,whiteAfter,blackAfter) == (joined,white,black)
      && GL.nodeCount final == GL.nodeCount grown)
  forM_ roots $ \root -> do
    check "old graph unchanged after allocation" (GL.freeze root primed == GL.freeze root final)
    check "old weighted count unchanged after allocation"
      (GL.measure fromIntegral root primed == GL.measure fromIntegral root final)
  checkLanguage "shared suffix counted for both prefixes" 3 expected joined final
  checkLanguage "white image after allocation" 3 (captured 0) whiteAfter final
  checkLanguage "black image after allocation" 3 (captured 1) blackAfter final
  let (newRoots,compacted) = GL.compact roots final
  case newRoots of
    [a',b',joined',white',black'] -> do
      check "compaction actually renumbers" (newRoots /= roots)
      checkLanguage "retained white image" 3 (captured 0) white' compacted
      checkLanguage "retained black image" 3 (captured 1) black' compacted
      let ((u,cw,cb),after) = runState (do
            u' <- GL.union b' a'
            cw' <- GL.capture 0 joined'
            cb' <- GL.capture 1 joined'
            pure (u',cw',cb')) compacted
      checkLanguage "union after compaction" 3 expected u after
      checkLanguage "white image after compaction" 3 (captured 0) cw after
      checkLanguage "black image after compaction" 3 (captured 1) cb after
    _ -> error "compaction changed number of roots"

runTests :: IO ()
runTests = do
  let words6 = wordsUpTo 6
  check "127 distinct leading-one encodings"
    (S.fromList (map encode words6) == S.fromList [1..127])
  check "wordLength matches all valid words"
    (all (\word -> GL.wordLength (encode word) == length word) words6)
  forM_ [1..6] $ \ranks -> forM_ words6 $ \word ->
    checkExpansion ("file " ++ show (ranks,word)) ranks 1 (S.singleton [word])

  let families = map S.fromList (subsequences [[[],[]], [[],[0]], [[0],[]], [[1],[1]]])
  forM_ families $ \a -> forM_ families $ \b -> do
    let action = do
          ra <- foldM (\r word -> GL.singleton (map encode word) >>= GL.union r) (-1) (S.toList a)
          rb <- foldM (\r word -> GL.singleton (map encode word) >>= GL.union r) (-1) (S.toList b)
          joined <- GL.union ra rb
          reversed <- GL.union rb ra
          repeated <- GL.union ra ra
          pure (joined,reversed,repeated)
        ((ab,ba,aa),arena) = runState action (GL.emptyArena 6)
        expected = S.map (map encode) (S.union a b)
    checkLanguage "union" 2 expected ab arena
    checkLanguage "reversed union" 2 expected ba arena
    checkLanguage "idempotent union" 2 (S.map (map encode) a) aa arena
    let (roots,compacted) = GL.compact [ab,ba,aa] arena
    forM_ (zip roots [expected,expected,S.map (map encode) a]) $ \(root,wanted) ->
      checkLanguage "compaction" 2 wanted root compacted
    checkExpansion "two-file union" 2 2 (S.union a b)

  let triples = S.fromList (sequence (replicate 3 (wordsUpTo 2)))
      selected = S.filter (\files -> sum (map encode files) `mod` 3 /= 0) triples
  checkExpansion "all three-file classes" 2 3 triples
  checkExpansion "overlapping shared suffixes" 2 3 selected
  checkExpansion "empty language" 6 3 S.empty
  checkExpansion "accepting terminal" 6 0 (S.singleton [])
  forM_ [0,1] $ \color -> forM_ (S.toList triples) $ \files -> do
    let (root,arena) = build (S.singleton files)
        (result,changed) = runState (GL.capture color root) arena
        expected = S.map (map encode) (captureOracle 6 color files)
    checkLanguage "capture image" 3 expected result changed
  forM_ [0,1] $ \color -> do
    let files = [replicate 6 color,[color],replicate 6 color]
        (root,arena) = build (S.singleton files)
        (result,changed) = runState (GL.capture color root) arena
    checkLanguage "full-file capture guard" 3
      (S.map (map encode) (captureOracle 6 color files)) result changed
  checkArenaReuse
  checkDeepUnion
  putStrLn "PASS: 762 single-file expansions, 256 union pairs, 4 other expansions, 688 capture images; arena/cache reuse, growth, compaction, deep state-threaded unions, and 4 terminal unions"

main :: IO ()
main = runTests
