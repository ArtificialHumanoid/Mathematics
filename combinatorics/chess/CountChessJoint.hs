module CountChessJoint where

import Control.Monad (forM, unless)
import Data.Bits (setBit, testBit)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', intercalate, nub)
import qualified Data.Map.Strict as M
import System.Directory (renameFile)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)
import System.Mem (performGC)
import Text.Read (readMaybe)

import qualified CountChessDirect as D
import qualified CountChessPawnExclusions as X

data Material = Material
  { whiteNonPawns :: !Int
  , blackNonPawns :: !Int
  , whitePawns :: !Int
  , blackPawns :: !Int
  } deriving (Eq, Ord, Show)

-- A mask records used origin files, not pawn identities. Minima merge
-- alternative injections; they must not contribute extra placement counts.
type OriginCosts = IM.IntMap Int

advanceOriginCosts :: Int -> Bool -> OriginCosts -> (Int,Int) -> OriginCosts
advanceOriginCosts n black costs (file,rank) = IM.fromListWith min
  [(setBit used origin,cost+abs (file-origin))
  | (used,cost) <- IM.toList costs, origin <- [0..n-1]
  , not (testBit used origin), abs (file-origin) <= radius]
  where radius = if black then n-3-rank else rank

minimumOriginCaptureCost :: Int -> Bool -> [(Int,Int)] -> Maybe Int
minimumOriginCaptureCost n black pawns
  | n < 3 || n > 8 || length pawns > n || length (nub pawns) /= length pawns = Nothing
  | any (\(f,r) -> f < 0 || f >= n || r < 0 || r > n-3) pawns = Nothing
  | IM.null final = Nothing
  | otherwise = Just (minimum (IM.elems final))
  where final = foldl' (advanceOriginCosts n black) (IM.singleton 0 0) pawns

-- Only a necessary capture-budget filter, not the entire joint predicate.
acceptsOriginCaptureBudget :: Material -> [(Int,Int)] -> [(Int,Int)] -> Bool
acceptsOriginCaptureBudget material white black =
  whitePawns material == length white && blackPawns material == length black
  && whiteNonPawns material >= 1 && blackNonPawns material >= 1
  && whiteNonPawns material <= 16 && blackNonPawns material <= 16
  && whiteMen <= 16 && blackMen <= 16
  && all (`notElem` black) white
  && case (minimumOriginCaptureCost 8 False white,minimumOriginCaptureCost 8 True black) of
    (Just wc,Just bc) -> wc <= 16-blackMen && bc <= 16-whiteMen
    _ -> False
  where
    whiteMen = whitePawns material + whiteNonPawns material
    blackMen = blackPawns material + blackNonPawns material

-- White/Black pawn counts, opposed files, White/Black minimum capture costs.
type OriginCostPawnTable = M.Map (Int,Int,Int,Int,Int) Integer

data OriginCostState = OriginCostState !OriginCosts !OriginCosts !Int !Int !Int !Bool
  deriving (Eq, Ord)

originCostPawnTable :: Int -> Int -> X.Branch -> OriginCostPawnTable
originCostPawnTable n limit branch
  | n < 3 || n > 8 || limit < 0 || limit > n = error "invalid board/pawn limit"
  | X.Target t <- branch, n < 5 || t < 0 || t >= n = error "invalid en-passant branch"
  | otherwise = M.fromListWith (+)
      [((w,b,o,minimum (IM.elems wc),minimum (IM.elems bc)),ways)
      | (OriginCostState wc bc w b o cap,ways) <- M.toList final
      , branch == X.Ordinary || cap]
  where
    initial = IM.singleton 0 0
    final = foldl' step (M.singleton (OriginCostState initial initial 0 0 0 False) 1) [0..n-1]
    step states file = M.foldlWithKey' advance M.empty states
      where
        patterns = [p | p@(X.FilePattern _ _ w b _ _) <- X.filePatterns n branch file,
          w <= limit, b <= limit]
        extend black costs mask = foldl' (advanceOriginCosts n black) costs
          [(file,r) | r <- [0..n-3], testBit mask r]
        advance acc (OriginCostState wc bc w b o cap) ways = foldl' add acc patterns
          where
            add dest (X.FilePattern wm bm dw db opposed capturer)
              | w+dw > limit || b+db > limit = dest
              | IM.null wc' || IM.null bc' = dest
              | otherwise = M.insertWith (+)
                  (OriginCostState wc' bc' (w+dw) (b+db) (o+opposed) (cap || capturer)) ways dest
              where wc' = extend False wc wm
                    bc' = extend True bc bm

data ConstraintSystem = Budget | BudgetOrigins | Joint deriving (Eq, Show)

captureApplies :: Material -> Bool
captureApplies material = whitePawns material == 8 && blackPawns material == 8

-- These are conditions on observations, not a requirement for one history
-- simultaneously witnessing every relaxed transition system.
accepts :: ConstraintSystem -> Material -> Bool -> Bool -> Bool -> Bool
accepts system material budget origins capture = budget
  && (system == Budget || origins)
  && (system /= Joint || not (captureApplies material) || capture)

data CaptureCounts = CaptureCounts
  { classes :: !Integer
  , classPawns :: !Integer
  , jointPawns :: !Integer
  , canonicalTargets :: !Integer
  } deriving (Eq, Show)

type CaptureTable = M.Map Material CaptureCounts

-- Ordinary boards and canonical EP targets, partitioned by occupied light squares.
type CaptureColorTable = M.Map Material (IM.IntMap (Integer,Integer))

data BishopModel = UnrestrictedBishops | SquareColorBishops CaptureColorTable
  deriving (Eq, Show)

captureMaterials :: [Material]
captureMaterials = [Material i j 8 8 | i <- [1..8], j <- [1..8]]

captureMaterialsThrough :: Int -> [Material]
captureMaterialsThrough maximumLoss =
  filter (\m -> 16-whiteNonPawns m-blackNonPawns m <= maximumLoss) captureMaterials

captureColorHeader :: Int -> [String]
captureColorHeader maximumLoss =
  ["Gourion/Hall square-color table v1; sixteen pawns; captures <= " ++ show maximumLoss
  ,"Columns: material, [(occupied light squares, ordinary boards, canonical EP targets)]."]

renderCaptureColorTable :: Int -> CaptureColorTable -> String
renderCaptureColorTable maximumLoss table = unlines (captureColorHeader maximumLoss
  ++ [show ((i,j,w,b),[(light,boards,ep) | (light,(boards,ep)) <- IM.toAscList bins])
     | (Material i j w b,bins) <- M.toAscList table])

parseCaptureColorTable :: Int -> String -> Either String CaptureColorTable
parseCaptureColorTable maximumLoss text = do
  table <- parseCaptureColorCheckpoint maximumLoss text
  if validCaptureColorTable maximumLoss table then Right table
    else Left "incomplete square-color table"

parseCaptureColorCheckpoint :: Int -> String -> Either String CaptureColorTable
parseCaptureColorCheckpoint maximumLoss text
  | maximumLoss < 0 || maximumLoss > 14 = Left "invalid capture range"
  | take 2 (lines text) /= captureColorHeader maximumLoss = Left "unsupported square-color table header"
  | otherwise = do
      rows <- mapM parse (drop 2 (lines text))
      let table = M.fromList rows
      if length rows /= M.size table || not (validCaptureColorRows maximumLoss table)
        then Left "duplicate or invalid square-color checkpoint"
        else Right table
  where
    parse line = case readMaybe line :: Maybe ((Int,Int,Int,Int),[(Int,Integer,Integer)]) of
      Just ((i,j,w,b),bins) ->
        let counts = IM.fromList [(light,(boards,ep)) | (light,boards,ep) <- bins]
        in if length bins == IM.size counts then Right (Material i j w b,counts)
           else Left "duplicate square-color bin"
      Nothing -> Left "malformed square-color table row"

validCaptureColorTable :: Int -> CaptureColorTable -> Bool
validCaptureColorTable maximumLoss table = validCaptureColorRows maximumLoss table
  && M.keys table == captureMaterialsThrough maximumLoss

validCaptureColorRows :: Int -> CaptureColorTable -> Bool
validCaptureColorRows maximumLoss table = maximumLoss >= 0 && maximumLoss <= 14
  && all (`elem` captureMaterialsThrough maximumLoss) (M.keys table)
  && all valid (M.elems table) && all symmetric (M.toList table)
  where
    valid bins = not (IM.null bins) && all (\(light,(boards,ep)) ->
      light >= 0 && light <= 16 && boards > 0 && ep >= 0 && ep <= 8*boards) (IM.toList bins)
    symmetric (Material i j w b,bins) = case M.lookup (Material j i b w) table of
      Nothing -> True
      Just other -> IM.map fst bins == IM.fromList
        [(16-light,boards) | (light,(boards,_)) <- IM.toList other]

colorTotals :: IM.IntMap (Integer,Integer) -> (Integer,Integer)
colorTotals = IM.foldl' (\(a,b) (c,d) -> (a+c,b+d)) (0,0)

colorMarginalsAgree :: CaptureTable -> CaptureColorTable -> Bool
colorMarginalsAgree captures = all (\(material,bins) -> case M.lookup material captures of
  Just row -> colorTotals bins == (jointPawns row,canonicalTargets row)
  Nothing -> False) . M.toList

parseCaptureTable :: String -> Either String CaptureTable
parseCaptureTable text = case lines text of
  first:second:body
    | first == "Exact Gourion/Hall sixteen-pawn counts through 14 non-pawn captures."
      && second == "Columns: material, classes, class-only pawns, joint pawns, canonical EP." -> do
        rows <- mapM parse body
        let table = M.fromList rows
        if length rows /= 64 || M.keys table /= captureMaterials then
          Left "capture table must contain each of the 64 materials exactly once"
        else if not (validCaptureTable table) then Left "invalid or asymmetric capture counts"
        else Right table
  _ -> Left "unsupported capture table header"
  where
    parse line = case readMaybe line :: Maybe ((Int,Int,Int,Int),Integer,Integer,Integer,Integer) of
      Just ((i,j,w,b),c,r,h,e) -> Right (Material i j w b,CaptureCounts c r h e)
      Nothing -> Left "malformed capture table row"

validCaptureTable :: CaptureTable -> Bool
validCaptureTable table = M.keys table == captureMaterials
  && all valid (M.elems table) && all symmetric (M.toList table)
  where
    valid row = classes row > 0 && jointPawns row > 0
      && jointPawns row <= classPawns row && canonicalTargets row >= 0
      && canonicalTargets row <= 8*jointPawns row
    symmetric (Material i j w b,row) =
      let other = table M.! Material j i b w
      in (classes row,classPawns row,jointPawns row)
          == (classes other,classPawns other,jointPawns other)

data CountComponents = CountComponents
  { diagrams :: !Integer
  , castlingDiagrams :: !Integer
  , enPassantDiagrams :: !Integer
  , castlingEnPassantDiagrams :: !Integer
  } deriving (Eq, Show)

ordinaryPositions :: CountComponents -> Integer
ordinaryPositions count = 2*(castlingDiagrams count + castlingEnPassantDiagrams count)

components :: CountComponents -> [Integer]
components c = [diagrams c,castlingDiagrams c,enPassantDiagrams c,
  castlingEnPassantDiagrams c,ordinaryPositions c]

addCounts :: CountComponents -> CountComponents -> CountComponents
addCounts (CountComponents a b c d) (CountComponents e f g h) = CountComponents (a+e) (b+f) (c+g) (d+h)

data OriginTables = OriginTables
  { unrestricted :: X.PawnTable
  , feasible :: X.PawnTable
  } deriving Show

-- Loading a saved table never starts an expensive regeneration implicitly.
loadOrigins :: IO (OriginTables,OriginTables)
loadOrigins = do
  fingerprint <- X.sourceFingerprint
  let directory = "publication/mcdonagh_exclusion_tables"
      load branch = do
        tables <- forM [X.Unrestricted,X.WhiteFailure,X.BlackFailure,X.BothFailures] $ \mode -> do
          text <- readFile (X.tablePath directory branch mode)
          record <- maybe (fail "malformed origin checkpoint") pure (readMaybe text)
          unless (X.recordSource record == fingerprint && X.recordBoard record == 8
            && X.recordLimit record == 8 && X.recordBranch record == branch
            && X.recordExclusion record == mode) (fail "origin checkpoint provenance mismatch")
          let table = X.recordTable record
          unless (all (>=0) table && all (\(w,b,o) -> w >= 0 && w <= 8 && b >= 0
            && b <= 8 && o >= 0 && o <= min w b) (M.keys table))
            (fail "invalid origin coefficients")
          pure table
        case tables of
          [base,white,black,both] -> do
            let survivors = X.subtractExclusions (base,white,black,both)
            unless (all (\(key,n) -> n <= M.findWithDefault 0 key base) (M.toList survivors))
              (fail "origin intersection exceeds its universe")
            pure (OriginTables base survivors)
          _ -> fail "origin table arity"
  ordinary <- load X.Ordinary
  targets <- mapM (load . X.Target) [0..3]
  let reflected field = M.map (*2) (M.unionsWith (+) (map field targets))
  pure (ordinary,OriginTables (reflected unrestricted) (reflected feasible))

data JointCounts = JointCounts
  { budgetCount :: CountComponents
  , originCount :: CountComponents
  , outsideCaptureDomain :: CountComponents
  , insideCaptureDomain :: CountComponents
  , jointCount :: CountComponents
  , completionWeights :: M.Map (Int,Int,Int,Int) (Integer,Integer)
  } deriving (Eq, Show)

-- Compile the necessary budget condition to the existing exact inventory
-- kernel. Optional stacking refinements and historical witness filters are off.
budgetWeights :: Int -> X.PawnTable -> M.Map (Int,Int,Int) (Integer,Integer)
budgetWeights reserved = M.mapWithKey $ \(w,b,o) _ ->
  let singleton = M.singleton (D.MaterialPawnKey w b 0 0 0 0 o) 1
      policy = D.DirectConstraintPolicy False False False
  in (D.boundForFixedRooksWithPolicy policy reserved singleton 0 0,
      D.castlingAnnotatedBoundWithPolicy policy reserved singleton)

-- The legacy capture-cost slots accept necessary per-color costs directly;
-- no stacking approximation or origin-assignment multiplicity is introduced.
originCostWeights :: Int -> OriginCostPawnTable -> M.Map (Int,Int,Int,Int,Int) (Integer,Integer)
originCostWeights reserved = M.mapWithKey $ \(w,b,o,wc,bc) _ ->
  let singleton = M.singleton (D.MaterialPawnKey w b 0 0 wc bc o) 1
      policy = D.DirectConstraintPolicy True False False
  in (D.boundForFixedRooksWithPolicy policy reserved singleton 0 0,
      D.castlingAnnotatedBoundWithPolicy policy reserved singleton)

countJoint :: OriginTables -> OriginTables -> CaptureTable -> Either String JointCounts
countJoint = countJointWith UnrestrictedBishops

countJointWith :: BishopModel -> OriginTables -> OriginTables -> CaptureTable -> Either String JointCounts
countJointWith model ordinary ep captures
  | not (validCaptureTable captures) = Left "conditional branch requires 64 valid material rows"
  | not containment = Left "capture/origin intersection exceeds budget/origin branch"
  | not modelValid = Left "square-color table must partition the complete scalar capture table"
  | not (and (zipWith (<=) (components inside) (components scalarInside))) =
      Left "bishop-color refinement exceeds unrestricted completions"
  | otherwise = Right (JointCounts base origins outside inside (addCounts outside inside) completionRows)
  where
    weights = budgetWeights 0 (unrestricted ordinary)
    epWeights = budgetWeights 2 (unrestricted ep)
    completionRows = M.union (M.mapKeys (\(w,b,o) -> (0,w,b,o)) weights)
      (M.mapKeys (\(w,b,o) -> (2,w,b,o)) epWeights)
    sumWeights ws = M.foldlWithKey' (\(a,b) key n ->
      let (x,y) = ws M.! key in (a+n*x,b+n*y)) (0,0)
    count tables targets =
      let (d,c) = sumWeights weights tables
          (e,ce) = sumWeights epWeights targets
      in CountComponents d c e ce
    base = count (unrestricted ordinary) (unrestricted ep)
    origins = count (feasible ordinary) (feasible ep)
    outside = count (nonCapture (feasible ordinary)) (nonCapture (feasible ep))
    nonCapture = M.filterWithKey (\(w,b,_) _ -> not (captureApplies (Material 1 1 w b)))
    old table (Material i j w b) = D.gourionMaterialPawnCount table (i,j,w,b)
    containment = all (\(m,row) -> jointPawns row <= old (feasible ordinary) m
      && canonicalTargets row <= old (feasible ep) m) (M.toList captures)
    materialCounts field = M.fromList
      [((i,j,w,b),field row) | (Material i j w b,row) <- M.toList captures]
    (captureD,captureC) = D.gourionSafeSubsetBounds 0 (materialCounts jointPawns)
    (captureE,captureCE) = D.gourionSafeSubsetBounds 2 (materialCounts canonicalTargets)
    scalarInside = CountComponents captureD captureC captureE captureCE
    modelValid = case model of
      UnrestrictedBishops -> True
      SquareColorBishops table -> validCaptureColorTable 14 table && colorMarginalsAgree captures table
    inside = case model of
      UnrestrictedBishops -> scalarInside
      SquareColorBishops table ->
        let counts field = M.fromList [(((i,j,w,b),light),field values)
              | (Material i j w b,bins) <- M.toList table, (light,values) <- IM.toList bins]
            (d,c) = D.gourionColorSubsetBounds 0 (counts fst)
            (e,ce) = D.gourionColorSubsetBounds 2 (counts snd)
        in CountComponents d c e ce

expectedJoint :: CountComponents
expectedJoint = CountComponents
  4256224655584461055623303908116089866222644964
  4270159458674221261689773021369611790948457941
  30719113554655776575084023383234970453269096
  30825663771189980416052054727318460891911920

expectedSquareColorJoint :: CountComponents
expectedSquareColorJoint = CountComponents
  4256224655533548654824760782701836047194671836
  4270159458623163575530661531265697855180562293
  30719113547180429320705708165882770579623080
  30825663763691330532485659944625925540049678

renderReport :: JointCounts -> String
renderReport = renderReportWith Nothing

renderReportWith :: Maybe String -> JointCounts -> String
renderReportWith model result = "{\n  \"schema\": 1,\n  \"target\": \"ordinary_positions\",\n"
  ++ "  \"capture_domain\": \"white_pawns = black_pawns = 8\",\n"
  ++ maybe "" (\name -> "  \"completion_model\": " ++ show name ++ ",\n") model
  ++ intercalate ",\n" ["  " ++ show name ++ ": " ++ record value
    | (name,value) <- [("budget",budgetCount result),("budget_origins",originCount result),
      ("outside_capture_domain",outsideCaptureDomain result),("inside_capture_domain",insideCaptureDomain result),
      ("joint",jointCount result)]] ++ "\n}\n"
  where
    record value = "{" ++ intercalate ", " [show key ++ ": " ++ show n
      | (key,n) <- zip ["diagrams","castling_diagrams","canonical_ep","castling_ep","positions"]
          (components value)] ++ "}"

main :: IO ()
main = do
  (ordinary,ep) <- loadOrigins
  captures <- readFile "publication/gourion_symbolic16_14.txt" >>= either fail pure . parseCaptureTable
  result <- either fail pure (countJoint ordinary ep captures)
  unless (components (originCount result) == [D.expectedHallDiagram,D.expectedHallCastlingDiagram,
    D.expectedHallEnPassant,D.expectedHallCastlingEnPassant,D.expectedHallPosition])
      (fail "budget/origin regression")
  unless (jointCount result == expectedJoint) (fail "joint-count regression")
  let report = renderReport result
      destination = "publication/joint_constraint_counts.json"
  writeFile (destination ++ ".tmp") report
  renameFile (destination ++ ".tmp") destination
  writeFile "publication/budget_completion_weights.txt" (show (M.toAscList (completionWeights result)) ++ "\n")
  putStr report

regenerateCapture :: IO ()
regenerateCapture = D.generateGourionSymbolic16 14 M.empty "publication/gourion_symbolic16_14.txt"

-- Separate, versioned checkpoints leave the scalar reproduction path unchanged.
generateCaptureColors :: Int -> FilePath -> IO ()
generateCaptureColors maximumLoss = generateCaptureColorsFrom maximumLoss M.empty

generateCaptureColorsFrom :: Int -> CaptureColorTable -> FilePath -> IO ()
generateCaptureColorsFrom maximumLoss initial destination = do
  hSetBuffering stdout LineBuffering
  captures <- readFile "publication/gourion_symbolic16_14.txt" >>= either fail pure . parseCaptureTable
  unless (validCaptureColorRows maximumLoss initial && colorMarginalsAgree captures initial)
    (fail "resume checkpoint disagrees with the scalar capture table")
  table <- D.foldGourionSymbolic16 maximumLoss (countMaterial captures) initial
  unless (validCaptureColorTable maximumLoss table) (fail "square-color material coverage mismatch")
  putStrLn ("PASS: square-color partitions recover scalar counts for " ++ show (M.size table) ++ " materials.")
  where
    countMaterial captures (a,b) root arena rows
      | M.member material rows = do
          putStrLn ("Reused square-color material " ++ show material)
          pure rows
      | otherwise = do
          let bins = D.gourionJointTotalsBy D.RetainSquareColors 8
                (D.gourionSymbolicRecognizer root arena) True
              row = M.singleton material bins
              rows' = M.union rows row
          unless (colorMarginalsAgree captures row) (fail "square-color marginal changed a scalar count")
          writeFile (destination ++ ".tmp") (renderCaptureColorTable maximumLoss rows')
          renameFile (destination ++ ".tmp") destination
          putStrLn ("Completed square-color material " ++ show material ++ ", bins " ++ show (IM.size bins))
          performGC
          pure rows'
      where material = Material (8-a) (8-b) 8 8

regenerateCaptureColors, resumeCaptureColors, pilotCaptureColors, mainSquareColors :: IO ()
regenerateCaptureColors = generateCaptureColors 14 "publication/gourion_square_colors16_14.txt"
resumeCaptureColors = do
  let destination = "publication/gourion_square_colors16_14.txt"
  initial <- readFile destination >>= either fail pure . parseCaptureColorCheckpoint 14
  generateCaptureColorsFrom 14 initial destination
pilotCaptureColors = generateCaptureColors 1 ".build/gourion_square_colors16_1.txt"
mainSquareColors = do
  (ordinary,ep) <- loadOrigins
  captures <- readFile "publication/gourion_symbolic16_14.txt" >>= either fail pure . parseCaptureTable
  colors <- readFile "publication/gourion_square_colors16_14.txt" >>= either fail pure . parseCaptureColorTable 14
  result <- either fail pure (countJointWith (SquareColorBishops colors) ordinary ep captures)
  unless (jointCount result == expectedSquareColorJoint) (fail "square-color joint-count regression")
  let destination = "publication/joint_square_color_counts.json"
      report = renderReportWith (Just "opposite-color original bishops on sixteen-pawn branch") result
  writeFile (destination ++ ".tmp") report
  renameFile (destination ++ ".tmp") destination
  putStr report

checkRegeneratedOrigins :: IO ()
checkRegeneratedOrigins = do
  let load directory branch mode = do
        text <- readFile (X.tablePath directory branch mode)
        maybe (fail "malformed origin checkpoint") pure (readMaybe text)
      identity record = (X.recordSource record,X.recordBoard record,X.recordLimit record,
        X.recordBranch record,X.recordExclusion record,X.recordTable record)
  mapM_ (\branch -> mapM_ (\mode -> do
    old <- load "publication/reference_origin_tables" branch mode
    new <- load "publication/mcdonagh_exclusion_tables" branch mode
    unless (identity old == identity new) (fail "regenerated origin coefficients changed"))
    [X.Unrestricted,X.WhiteFailure,X.BlackFailure,X.BothFailures]) (X.Ordinary : map X.Target [0..3])
  putStrLn "PASS: all 20 regenerated origin tables agree coefficientwise."
