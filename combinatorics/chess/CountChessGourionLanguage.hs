module CountChessGourionLanguage
  ( Arena, emptyArena, singleton, union, capture, compact, freeze, measure
  , nodeCount, wordLength, squareChoices
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (State, get, gets, modify', runState)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- Zero accepts an empty suffix; minus one rejects. Every other node maps a
-- file word to its suffix language. Interning and union remove history witnesses.
data Arena = Arena
  { capacity :: !Int
  , nextId :: !Int
  , nodes :: !(IM.IntMap [(Int,Int)])
  , unique :: !(M.Map [(Int,Int)] Int)
  , unions :: !(M.Map (Int,Int) Int)
  , captures :: !(M.Map (Int,Int) Int)
  , transfers :: !(IM.IntMap [(Int,Int)])
  }

emptyArena :: Int -> Arena
emptyArena cap
  | cap < 1 || cap > 6 = error "invalid file-word capacity"
  | otherwise = Arena cap 1 IM.empty M.empty M.empty M.empty IM.empty

nodeCount :: Arena -> Int
nodeCount = IM.size . nodes

intern :: [(Int,Int)] -> State Arena Int
intern input = do
  let edges = filter ((/= -1) . snd) input
  if null edges then pure (-1) else do
    known <- gets unique
    case M.lookup edges known of
      Just i -> pure i
      Nothing -> do
        i <- gets nextId
        modify' $ \a -> a { nextId = i+1, nodes = IM.insert i edges (nodes a)
                          , unique = M.insert edges i (unique a) }
        pure i

singleton :: [Int] -> State Arena Int
singleton [] = pure 0
singleton (word:rest) = do
  cap <- gets capacity
  if word < 1 || wordLength word > cap then error "invalid singleton word" else do
    child <- singleton rest
    intern [(word,child)]

union :: Int -> Int -> State Arena Int
union a b
  | a == b = pure a
  | a == -1 = pure b
  | b == -1 = pure a
  | a == 0 || b == 0 = error "cannot union different suffix lengths"
  | otherwise = do
      let key = (min a b,max a b)
      cached <- gets (M.lookup key . unions)
      case cached of
        Just result -> pure result
        Nothing -> do
          table <- gets nodes
          edges <- merge (table IM.! a) (table IM.! b)
          result <- intern edges
          modify' $ \s -> s { unions = M.insert key result (unions s) }
          pure result
  where
    merge [] ys = pure ys
    merge xs [] = pure xs
    merge xs@((x,i):xt) ys@((y,j):yt)
      | x < y = ((x,i):) <$> merge xt ys
      | y < x = ((y,j):) <$> merge xs yt
      | otherwise = do
          child <- union i j
          rest <- merge xt yt
          pure ((x,child):rest)

wordLength :: Int -> Int
wordLength word
  | word < 1 = error "invalid file word"
  | word == 1 = 0
  | otherwise = 1 + wordLength (word `div` 2)

decode :: Int -> [Int]
decode = reverse . bits
  where
    bits 1 = []
    bits x = x `mod` 2 : bits (x `div` 2)

encode :: [Int] -> Int
encode = foldl' (\a b -> 2*a+b) 1

pairTransfers :: Int -> Int -> Int -> State Arena [(Int,Int)]
pairTransfers color x y = do
  let key = color*16384+x*128+y
  cached <- gets (IM.lookup key . transfers)
  case cached of
    Just result -> pure result
    Nothing -> do
      cap <- gets capacity
      let move left right =
            [(encode (take k left ++ drop (k+1) left),
              encode (take l right ++ [color] ++ drop l right))
            | (k,pawn) <- zip [0..] left, pawn == color
            , length right < cap, l <- [0..length right]]
          a = decode x; b = decode y
          result = S.toAscList (S.fromList
            (move a b ++ [(v,u) | (u,v) <- move b a]))
      modify' $ \s -> s { transfers = IM.insert key result (transfers s) }
      pure result

-- The image under exactly one pawn-on-piece capture, in either direction
-- across any adjacent-file boundary. A piece-on-piece capture is identity.
capture :: Int -> Int -> State Arena Int
capture color root
  | color < 0 || color > 1 = error "invalid pawn color"
  | root <= 0 = pure (-1)
  | otherwise = do
      cached <- gets (M.lookup (color,root) . captures)
      case cached of
        Just result -> pure result
        Nothing -> do
          table <- gets nodes
          let edges = table IM.! root
          later <- mapM (\(word,child) -> do
            changed <- capture color child
            pure (word,changed)) edges >>= intern
          images <- mapM (\(x,child) -> case IM.lookup child table of
            Nothing -> pure []
            Just second -> concat <$> mapM (\(y,rest) -> do
              outputs <- pairTransfers color x y
              pure [(u,(v,rest)) | (u,v) <- outputs]) second) edges
          let groups = M.fromListWith (++)
                [(x,[(y,child)]) | (x,(y,child)) <- concat images]
          hereEdges <- mapM (\(word,second) -> do
            let byWord = M.fromListWith (++) [(y,[child]) | (y,child) <- second]
            childEdges <- mapM (\(y,rs) -> do
              r <- foldM union (-1) rs
              pure (y,r)) (M.toAscList byWord)
            child <- intern childEdges
            pure (word,child)) (M.toAscList groups)
          here <- intern hereEdges
          result <- union later here
          modify' $ \s -> s { captures = M.insert (color,root) result (captures s) }
          pure result

-- Retain only a completed frontier, releasing temporary union/image nodes.
compact :: [Int] -> Arena -> ([Int],Arena)
compact roots old = (result,new)
  where
    initial = (emptyArena (capacity old)) { transfers = transfers old }
    (result,(new,_)) = runState (mapM copy roots) (initial,IM.empty)
    copy :: Int -> State (Arena,IM.IntMap Int) Int
    copy i
      | i <= 0 = pure i
      | otherwise = do
          (_,known) <- get
          case IM.lookup i known of
            Just j -> pure j
            Nothing -> do
              edges <- mapM (\(word,child) -> do
                child' <- copy child
                pure (word,child')) (nodes old IM.! i)
              (current,cache) <- get
              let (j,current') = runState (intern edges) current
              modify' (const (current',IM.insert i j cache))
              pure j

freeze :: Int -> Arena -> IM.IntMap [(Int,Int)]
freeze root arena = visit root IM.empty
  where
    visit i found
      | i <= 0 || IM.member i found = found
      | otherwise = let edges = nodes arena IM.! i
                    in foldl' (\acc (_,child) -> visit child acc)
                         (IM.insert i edges found) edges

measure :: (Int -> Integer) -> Int -> Arena -> Integer
measure weight root arena = fst (runState (count root) IM.empty)
  where
    count :: Int -> State (IM.IntMap Integer) Integer
    count (-1) = pure 0
    count 0 = pure 1
    count i = do
      cached <- gets (IM.lookup i)
      case cached of
        Just result -> pure result
        Nothing -> do
          terms <- mapM (\(word,child) -> (weight word *) <$> count child)
            (nodes arena IM.! i)
          let result = sum terms
          modify' (IM.insert i result)
          pure result

-- Expand each file word into exactly 'ranks' square choices (empty, White,
-- Black). Equal residual square languages share nodes before counting them.
squareChoices :: Int -> Int -> IM.IntMap [(Int,Int)] -> (Int,IM.IntMap [(Int,Int)])
squareChoices ranks root input
  | ranks < 1 || ranks > 6 = error "invalid rank strip"
  | otherwise = (result,freeze result arena)
  where
    (result,(arena,_,_)) = runState (convert root) (emptyArena ranks,IM.empty,M.empty)
    emit :: [(Int,Int)] -> State (Arena,IM.IntMap Int,M.Map (Int,[(Int,Int)]) Int) Int
    emit edges = do
      (a,files,parts) <- get
      let (i,a') = runState (intern edges) a
      modify' (const (a',files,parts))
      pure i
    convert :: Int -> State (Arena,IM.IntMap Int,M.Map (Int,[(Int,Int)]) Int) Int
    convert i
      | i <= 0 = pure i
      | otherwise = do
          (_,files,_) <- get
          case IM.lookup i files of
            Just j -> pure j
            Nothing -> do
              edges <- mapM (\(word,child) -> do
                child' <- convert child
                pure (word,child')) (input IM.! i)
              j <- expand ranks edges
              modify' (\(a,f,p) -> (a,IM.insert i j f,p))
              pure j
    expand :: Int -> [(Int,Int)]
      -> State (Arena,IM.IntMap Int,M.Map (Int,[(Int,Int)]) Int) Int
    expand left edges = do
      let viable = filter ((<=left) . wordLength . fst) edges
          key = (left,viable)
      (_,_,parts) <- get
      case M.lookup key parts of
        Just i -> pure i
        Nothing -> do
          i <- case (left,viable) of
            (_,[]) -> pure (-1)
            (0,[(1,child)]) -> pure child
            (0,_) -> error "nonunique completed file word"
            _ -> do
              empty <- expand (left-1) viable
              colored <- mapM (\color -> do
                next <- expand (left-1)
                  [(word-(1+color)*half,child)
                  | (word,child) <- viable, word > 1
                  , let half = 2^(wordLength word-1)
                  , word `div` half `mod` 2 == color]
                pure (color+1,next)) [0,1]
              emit ((0,empty):colored)
          modify' (\(a,f,p) -> (a,f,M.insert key i p))
          pure i
