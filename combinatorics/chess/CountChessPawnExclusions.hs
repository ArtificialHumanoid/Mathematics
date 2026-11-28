{-# LANGUAGE BangPatterns #-}

-- Exact Hall-shadow exclusions on the ordinary (not cylindrical) pawn strip.
-- Mathematics: Colin McDonagh, arXiv:2202.00428, Sections 2--3.
-- This independent implementation uses reduced Boolean decision diagrams,
-- not origin-assignment multiplicities or the upstream component enumerator.
module CountChessPawnExclusions where

import Control.Exception (evaluate)
import Control.Monad (foldM, forM_, unless)
import Control.Monad.State.Strict (State, get, gets, modify', runState)
import Data.Bits (setBit, testBit)
import Data.List (foldl')
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import System.Process (readProcess)
import Text.Read (readMaybe)

type PawnTable = M.Map (Int, Int, Int) Integer

data Branch = Ordinary | Target !Int deriving (Eq, Ord, Read, Show)
data Exclusion = Unrestricted | WhiteFailure | BlackFailure | BothFailures
  deriving (Eq, Ord, Read, Show)

requiresWhite, requiresBlack :: Exclusion -> Bool
requiresWhite ex = ex == WhiteFailure || ex == BothFailures
requiresBlack ex = ex == BlackFailure || ex == BothFailures

-- Square indices run up each file, with rank 0 meaning chess rank 2.
obstructions :: Int -> Bool -> [([Int], Int)]
obstructions n black
  | n < 3 = error "board width must be at least 3"
  | otherwise =
      [(shadow, b-a+2) | a <- [0 .. n-1], b <- [a .. n-1], b-a+1 < n,
        let shadow = [f*(n-2)+r | f <- [0 .. n-1], r <- [0 .. n-3],
              let radius = if black then n-3-r else r,
              max 0 (f-radius) >= a, min (n-1) (f+radius) <= b],
        length shadow > b-a+1]

data Node = Node !Int !Int !Int deriving (Eq, Ord, Show)
data Builder = Builder
  { nextNode :: !Int
  , nodes :: !(IM.IntMap Node)
  , unique :: !(M.Map Node Int)
  , unions :: !(M.Map (Int, Int) Int)
  }

emptyBuilder :: Builder
emptyBuilder = Builder 2 IM.empty M.empty M.empty

node :: Int -> Int -> Int -> State Builder Int
node _ lo hi | lo == hi = pure lo
node level lo hi = do
  let key = Node level lo hi
  found <- gets (M.lookup key . unique)
  case found of
    Just i -> pure i
    Nothing -> do
      i <- gets nextNode
      modify' (\s -> s {nextNode = i+1, nodes = IM.insert i key (nodes s),
        unique = M.insert key i (unique s)})
      pure i

atLeast :: [Int] -> Int -> State Builder Int
atLeast variables k = do
  values <- foldM step (1 : replicate k 0) (reverse variables)
  pure (values !! k)
  where
    step suffix v = do
      rest <- sequence [node v (suffix !! j) (suffix !! (j-1)) | j <- [1..k]]
      pure (1 : rest)

union :: Int -> Int -> State Builder Int
union a b
  | a == 1 || b == 1 = pure 1
  | a == 0 = pure b
  | b == 0 || a == b = pure a
  | a > b = union b a
  | otherwise = do
      cached <- gets (M.lookup (a,b) . unions)
      case cached of
        Just i -> pure i
        Nothing -> do
          s <- get
          let Node va la ha = nodes s IM.! a
              Node vb lb hb = nodes s IM.! b
              v = min va vb
          lo <- union (if va == v then la else a) (if vb == v then lb else b)
          hi <- union (if va == v then ha else a) (if vb == v then hb else b)
          i <- node v lo hi
          modify' (\t -> t {unions = M.insert (a,b) i (unions t)})
          pure i

data Diagram = Diagram !Int !(IM.IntMap Node) deriving Show

failureDiagram :: Int -> Bool -> Diagram
failureDiagram n black = Diagram root (nodes built)
  where
    (root, built) = runState build emptyBuilder
    build = foldM (\acc (vs,k) -> atLeast vs k >>= union acc) 0 (obstructions n black)

follow :: Diagram -> Int -> Int -> Bool -> Int
follow _ i _ _ | i < 2 = i
follow (Diagram _ ns) i level occupied = case ns IM.! i of
  Node v lo hi
    | v == level -> if occupied then hi else lo
    | v > level -> i
    | otherwise -> error "decision diagram variable order"

oneColorExclusions :: Int -> [Integer]
oneColorExclusions n = [M.findWithDefault 0 p result | p <- [0..n]]
  where
    diagram@(Diagram root _) = failureDiagram n False
    final = foldl' step (M.singleton (root,0) 1) [0..n*(n-2)-1]
    step states level = M.foldlWithKey' (advance level) M.empty states
    advance level acc (i,p) ways = foldl' add acc [False,True]
      where
        add dest taken =
          let p' = p + fromEnum taken
              j = follow diagram i level taken
          in if j == 0 || p' > n then dest else M.insertWith (+) (j,p') ways dest
    result = M.fromListWith (+) [(p,v) | ((i,p),v) <- M.toList final, i == 1]

data FilePattern = FilePattern !Int !Int !Int !Int !Int !Bool deriving (Eq, Ord, Show)

filePatterns :: Int -> Branch -> Int -> [FilePattern]
filePatterns n branch file =
  [FilePattern wm bm w b opposed capturer
  | ds <- sequence (replicate (n-2) [0,1,2 :: Int])
  , case branch of
      Target t | file == t -> ds !! 0 == 0 && ds !! 1 == 0 && ds !! 2 == 1
      _ -> True
  , let mask c = foldl' setBit 0 [r | (r,d) <- zip [0..] ds, d == c]
        wm = mask 1; bm = mask 2
        w = length (filter (==1) ds); b = length (filter (==2) ds)
        occupied = filter (/=0) ds
        opposed = fromEnum (any (==(1,2)) (zip occupied (drop 1 occupied)))
        capturer = case branch of
          Target t -> abs (file-t) == 1 && ds !! 2 == 2
          Ordinary -> False]

data Key = Key !Int !Int !Int !Int !Int !Bool deriving (Eq, Ord, Show)
data Transition = Transition !Int !Int !Int !Int !Int !Bool deriving (Eq, Ord, Show)

-- File-at-a-time reference implementation retained as a cross-check.
jointTableByFiles :: Int -> Int -> Branch -> Exclusion -> PawnTable
jointTableByFiles n limit branch ex
  | n < 3 || limit < 0 || limit > n = error "invalid board/pawn limit"
  | Target t <- branch, n < 5 || t < 0 || t >= n = error "invalid en-passant branch"
  | otherwise = M.fromListWith (+)
      [((w,b,o),ways) | (Key a bdd w b o cap,ways) <- M.toList final,
        a == 1, bdd == 1, branch == Ordinary || cap]
  where
    wd@(Diagram wr _) = if requiresWhite ex then failureDiagram n False else Diagram 1 IM.empty
    bd@(Diagram br _) = if requiresBlack ex then failureDiagram n True else Diagram 1 IM.empty
    final = foldl' step (M.singleton (Key wr br 0 0 0 False) 1) [0..n-1]
    step states file = M.foldlWithKey' advance M.empty states
      where
        patterns = filePatterns n branch file
        pairs = M.fromList [( (a,b), ()) | Key a b _ _ _ _ <- M.keys states]
        transitions = M.mapWithKey (\(a,b) _ -> transitionsFor file patterns a b) pairs
        advance acc (Key a b w k o cap) ways =
          foldl' add acc (transitions M.! (a,b))
          where
            add dest (Transition a' b' dw db do' capturer,mult)
              | w+dw > limit || k+db > limit = dest
              | otherwise = M.insertWith (+)
                  (Key a' b' (w+dw) (k+db) (o+do') (cap || capturer)) (ways*mult) dest
    transitionsFor file patterns a b = M.toList (M.fromListWith (+)
      [(Transition a' b' w k o cap, 1 :: Integer)
      | FilePattern wm bm w k o cap <- patterns
      , w <= limit, k <= limit
      , let descend diagram i mask = foldl'
              (\j r -> follow diagram j (file*(n-2)+r) (testBit mask r)) i [0..n-3]
            a' = descend wd a wm; b' = descend bd b bm
      , a' /= 0, b' /= 0])

jointTable :: Int -> Int -> Branch -> Exclusion -> PawnTable
jointTable n limit branch ex
  | n < 3 || limit < 0 || limit > n = error "invalid board/pawn limit"
  | Target t <- branch, n < 5 || t < 0 || t >= n = error "invalid en-passant branch"
  | toInteger wa * toInteger ba * toInteger stateBase > toInteger (maxBound :: Int) =
      error "packed state exceeds Int capacity"
  | otherwise = M.fromListWith (+)
      [((w,b,o),ways) | (key,ways) <- IM.toList final,
        let (a,z,w,b,o,cap,_) = decode key,
        a == 1, z == 1, branch == Ordinary || cap]
  where
    wd@(Diagram wr wn) = if requiresWhite ex then failureDiagram n False else Diagram 1 IM.empty
    bd@(Diagram br bn) = if requiresBlack ex then failureDiagram n True else Diagram 1 IM.empty
    size ns = if IM.null ns then 2 else fst (IM.findMax ns)+1
    wa = size wn; ba = size bn
    countBase = limit+1
    stateBase = countBase*countBase*(n+1)*6
    encode a z w b o cap local = (a*ba+z)*stateBase
      + (((w*countBase+b)*(n+1)+o)*2+fromEnum cap)*3+local
    decode key =
      let (pair,counters) = key `divMod` stateBase
          (a,z) = pair `divMod` ba
          (r,local) = counters `divMod` 3
          (s,cap) = r `divMod` 2
          (t,o) = s `divMod` (n+1)
          (w,b) = t `divMod` countBase
      in (a,z,w,b,o,cap == 1,local)
    final = foldl' step (IM.singleton (encode wr br 0 0 0 False 0) 1) [0..n*(n-2)-1]
    step states level = IM.foldlWithKey' advance IM.empty states
      where
        (file,rank) = level `divMod` (n-2)
        choices = case branch of
          Target t | file == t && rank < 2 -> [0]
                   | file == t && rank == 2 -> [1]
          _ -> [0,1,2 :: Int]
        canCapture = case branch of Target t -> abs (file-t) == 1 && rank == 2; _ -> False
        advance acc key ways = foldl' add acc choices
          where
            (a,z,w,b,o,cap,local) = decode key
            add dest digit
              | a' == 0 || z' == 0 || w' > limit || b' > limit = dest
              | otherwise = IM.insertWith (+) (encode a' z' w' b' o' cap' local') ways dest
              where
                a' = follow wd a level (digit == 1)
                z' = follow bd z level (digit == 2)
                w' = w + fromEnum (digit == 1)
                b' = b + fromEnum (digit == 2)
                newOpposition = local == 1 && digit == 2
                o' = o + fromEnum newOpposition
                cap' = cap || (canCapture && digit == 2)
                local' | rank == n-3 = 0
                       | newOpposition = 2
                       | local == 0 && digit == 1 = 1
                       | otherwise = local

exclusionTables :: Int -> Int -> Branch -> (PawnTable,PawnTable,PawnTable,PawnTable)
exclusionTables n limit branch =
  (count Unrestricted, count WhiteFailure, count BlackFailure, count BothFailures)
  where count = jointTable n limit branch

subtractExclusions :: (PawnTable,PawnTable,PawnTable,PawnTable) -> PawnTable
subtractExclusions (base, ew, eb, both)
  | any (<0) result = error "negative exclusion coefficient"
  | otherwise = M.filter (/=0) result
  where result = M.unionsWith (+) [base, M.map negate ew, M.map negate eb, both]

-- Completed tables only. Source identity prevents resuming across algorithm edits.
data TableRecord = TableRecord
  { recordSource :: String
  , recordBoard :: Int
  , recordLimit :: Int
  , recordBranch :: Branch
  , recordExclusion :: Exclusion
  , recordSeconds :: Double
  , recordTable :: PawnTable
  } deriving (Read, Show)

tablePath :: FilePath -> Branch -> Exclusion -> FilePath
tablePath directory branch ex = directory </> (branchName ++ "-" ++ show ex ++ ".txt")
  where branchName = case branch of Ordinary -> "ordinary"; Target t -> "target-" ++ show t

sourceFingerprint :: IO String
sourceFingerprint = readProcess "sha256sum" ["CountChessPawnExclusions.hs"] ""

writePawnTables :: FilePath -> IO ()
writePawnTables directory = do
  fingerprint <- sourceFingerprint
  createDirectoryIfMissing True directory
  forM_ (Ordinary : map Target [0..3]) $ \branch ->
    forM_ [Unrestricted, WhiteFailure, BlackFailure, BothFailures] $ \ex -> do
      let path = tablePath directory branch ex
      exists <- doesFileExist path
      previous <- if exists then readMaybe <$> readFile path else pure Nothing
      case previous of
        Just r | recordSource r == fingerprint, recordBoard r == 8,
          recordLimit r == 8, recordBranch r == branch, recordExclusion r == ex ->
            putStrLn ("Verified checkpoint " ++ path)
        _ -> do
          putStrLn ("Computing " ++ show (branch,ex))
          hFlush stdout
          start <- getMonotonicTimeNSec
          let table = jointTable 8 8 branch ex
          total <- evaluate (sum table)
          end <- getMonotonicTimeNSec
          current <- sourceFingerprint
          unless (current == fingerprint) (error "source changed during computation")
          let seconds = fromIntegral (end-start) / 1e9
              record = TableRecord fingerprint 8 8 branch ex seconds table
          writeFile (path ++ ".tmp") (show record ++ "\n")
          renameFile (path ++ ".tmp") path
          putStrLn ("Completed " ++ show (branch,ex,total,seconds))
          hFlush stdout

runTableAudit :: IO ()
runTableAudit = writePawnTables "publication/mcdonagh_exclusion_tables"
