module CountChessDirect where

import Control.Exception (evaluate)
import Control.Monad (foldM)
import Control.Monad.State.Strict (runState)
import Data.Array (Array, (!), array)
import Data.Bits ((.&.), (.|.), popCount, shiftL, shiftR, testBit)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', stripPrefix)
import qualified Data.Map.Strict as M
import Data.Ratio (denominator, numerator, (%))
import qualified Data.Set as S
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails(..), RTSStats(..), getRTSStats, getRTSStatsEnabled)
import System.Directory (renameFile)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)
import System.Mem (performGC)

import qualified CountChessGourionLanguage as GL
import qualified CountChessPawnExclusions as X

data FileKind
  = OrdinaryFile
  | EnPassantTargetFile
  | EnPassantAdjacentFile
  | EnPassantCapturerFile
  deriving (Eq, Ord, Show)

data FileOption = FileOption
  { optionWhite :: !Int
  , optionBlack :: !Int
  , optionHasCapturer :: !Bool
  , optionOpposed :: !Bool
  , optionOpposingPairs :: !Int
  , optionFixedOpposingPairs :: !Int
  , optionMultiplicity :: !Integer
  }
  deriving (Eq, Ord, Show)

data PawnKey = PawnKey
  { pawnWhite :: !Int
  , pawnBlack :: !Int
  , pawnWhiteEdge :: !Int
  , pawnBlackEdge :: !Int
  , pawnWhiteMissing :: !Int
  , pawnBlackMissing :: !Int
  , pawnWhiteCaptures :: !Int
  , pawnBlackCaptures :: !Int
  , pawnOpposedFiles :: !Int
  }
  deriving (Eq, Ord, Show)

data EnPassantPawnKey = EnPassantPawnKey !PawnKey !Bool
  deriving (Eq, Ord, Show)

data SpecialFileSupport = SpecialFileSupport
  { supportHasCapturer :: !Bool
  , supportOpposed :: !Bool
  , supportFixedOpposed :: !Bool
  }
  deriving (Eq, Ord, Show)

data TrompEnPassantSupportKey = TrompEnPassantSupportKey
  { supportPawnKey :: !PawnKey
  , supportTargetFile :: !SpecialFileSupport
  , supportLeftFile :: !SpecialFileSupport
  , supportRightFile :: !SpecialFileSupport
  }
  deriving (Eq, Ord, Show)

data MaterialPawnKey = MaterialPawnKey
  { materialWhite :: !Int
  , materialBlack :: !Int
  , materialWhiteMissing :: !Int
  , materialBlackMissing :: !Int
  , materialWhiteCaptures :: !Int
  , materialBlackCaptures :: !Int
  , materialOpposedFiles :: !Int
  }
  deriving (Eq, Ord, Show)

type PawnTable = M.Map PawnKey Integer

type MaterialPawnTable = M.Map MaterialPawnKey Integer

type OpposedFilePawnTable = M.Map (Int, Int, Int) Integer

data WitnessCounts = WitnessCounts
  !Integer
  !Integer
  !Integer
  !Integer
  !Integer
  !Integer
  !Integer
  !Integer
  !Integer
  deriving (Eq, Show)

type WitnessPawnTable = M.Map PawnKey WitnessCounts

type WitnessEnPassantPawnTable = M.Map EnPassantPawnKey WitnessCounts

type WitnessMaterialPawnTable = M.Map MaterialPawnKey WitnessCounts

type Polynomial = M.Map Int Rational

data DirectConstraintPolicy = DirectConstraintPolicy
  { useStackingCaptureCosts :: !Bool
  , useMissingFileCaptureCosts :: !Bool
  , useNonOpposedFileCaptureFloor :: !Bool
  }
  deriving (Eq, Show)

stackingRefinementPolicy :: DirectConstraintPolicy
stackingRefinementPolicy = DirectConstraintPolicy True True True

directConstraintPolicy :: DirectConstraintPolicy
directConstraintPolicy = stackingRefinementPolicy

trompConstraintPolicy :: DirectConstraintPolicy
trompConstraintPolicy = DirectConstraintPolicy False False False

emptySquare, whitePawn, blackPawn :: Int
emptySquare = 0
whitePawn = 1
blackPawn = 2

expectedDiagram, expectedCastlingDiagram :: Integer
expectedDiagram = 4146624203560538576940874171988016549647056680
expectedCastlingDiagram = 4160202137290253743011472367638764703285758621

expectedEnPassant, expectedCastlingEnPassant, expectedPosition :: Integer
expectedEnPassant = 29276526270032893340668221424552275310621748
expectedCastlingEnPassant = 29378070568110509470805845587185601641811844
expectedPosition = 8379160415716728504964556426451900609855140930

expectedWitnessDiagram, expectedWitnessCastlingDiagram :: Integer
expectedWitnessDiagram = 4202334108344805445000090613601832545563575080
expectedWitnessCastlingDiagram = 4216090217724351211765960306207827362645370429

expectedWitnessEnPassant, expectedWitnessCastlingEnPassant, expectedWitnessPosition :: Integer
expectedWitnessEnPassant = 30513422249918101281265348599999205628629268
expectedWitnessCastlingEnPassant = 30619203799882184742386117427030964842637768
expectedWitnessPosition = 8493418843048466793016692847269716654976016394

expectedFullyWitnessWeightedPosition, expectedWithoutStackingPosition :: Integer
expectedFullyWitnessWeightedPosition = 8493495019295382478320752386324516783534391802
expectedWithoutStackingPosition = 8499864161891550922900025004349662638211901618

chinchalkarPublishedPositionBoundApprox :: Integer
-- Chinchalkar, ICGA Journal 19(3), 1996, doi:10.3233/ICG-1996-19305.
chinchalkarPublishedPositionBoundApprox = 177894 * 10 ^ (41 :: Int)

trompReportedPositionCount :: Integer
trompReportedPositionCount = 8726713169886222032347729969256422370854716254

expectedSameConstraintDiagram, expectedSameConstraintCastlingDiagram :: Integer
expectedSameConstraintDiagram = 4257746766135666317867459983073019633234774240
expectedSameConstraintCastlingDiagram = 4271686445839170011717507921451551009160078957

expectedSameConstraintEnPassant, expectedSameConstraintCastlingEnPassant, expectedSameConstraintPosition :: Integer
expectedSameConstraintEnPassant = 30250603647325020665391890341945559602568672
expectedSameConstraintCastlingEnPassant = 30355520436368278840909677096627223054595288
expectedSameConstraintPosition = 8604083932551076581116835197096356464429348490

expectedCoverageSafeEnPassant, expectedCoverageSafeCastlingEnPassant, expectedCoverageSafePosition :: Integer
expectedCoverageSafeEnPassant = 30731776674133378491302718052458615889941152
expectedCoverageSafeCastlingEnPassant = 30838370081882580010023047255822531006248316
expectedCoverageSafePosition = 8605049631842105183455061937414747080332654546

expectedHallDiagram, expectedHallCastlingDiagram, expectedHallEnPassant :: Integer
expectedHallDiagram = 4256224664067658279718630866512601069098956564
expectedHallCastlingDiagram = 4270159467180903654426194281909986194436496681
expectedHallEnPassant = 30719114629900091413987431378814136723737956

expectedHallCastlingEnPassant, expectedHallPosition :: Integer
expectedHallCastlingEnPassant = 30825664849692556003574427336496785329901330
expectedHallPosition = 8601970264061192420859537418492965959532796022

expectedNoPromotionDiagram, expectedNoPromotionOriginDiagram :: Integer
expectedNoPromotionDiagram = 5776739872449646559210981031202909765056
expectedNoPromotionOriginDiagram = 5524179105376485052672838564724468229900

expectedGourionWeightedDiagram, expectedGourionWeightedOriginDiagram :: Integer
expectedGourionWeightedDiagram = 1790885132090904414130993800778785367680
expectedGourionWeightedOriginDiagram = 1710571846439642198322173812567098879168

expectedPawnCountBudgetDiagram, expectedPawnCountBudgetEnPassant :: Integer
expectedPawnCountBudgetDiagram = 23937533792747905898433845980097921846050276105440
expectedPawnCountBudgetEnPassant = 153524543894973791654723904685898450782703061152

expectedPawnCountBudgetCastlingDiagram, expectedPawnCountBudgetCastlingEnPassant :: Integer
expectedPawnCountBudgetCastlingDiagram = 24029216450288956527327591406613187624137546113053
expectedPawnCountBudgetCastlingEnPassant = 154152597768143510774404229679385790330168004320

expectedPawnCountBudgetPosition :: Integer
expectedPawnCountBudgetPosition = 48366738096114200076203991272585146828935428234746

expectedOpposedFileDiagram, expectedOpposedFileEnPassant :: Integer
expectedOpposedFileDiagram = 13680783899030419909195163054424496159924643040
expectedOpposedFileEnPassant = 118110671576578075492499643383430603440723552

expectedOpposedFileCastlingDiagram, expectedOpposedFileCastlingEnPassant :: Integer
expectedOpposedFileCastlingDiagram = 13724613181464761560737776750402428397824418037
expectedOpposedFileCastlingEnPassant = 118512071323211357428329850252962965133990128

expectedOpposedFilePosition :: Integer
expectedOpposedFilePosition = 27686250505575945836332213201310782725916816330

digits6 :: Int -> [Int]
digits6 encoded = take 6 (go encoded ++ repeat 0)
  where
    go 0 = []
    go value =
      let (rest, digit) = value `divMod` 3
       in digit : go rest

fileOptions :: FileKind -> [FileOption]
fileOptions kind =
  [ FileOption white black capturer (opposingPairs > 0) opposingPairs fixedOpposingPairs multiplicity
  | ((white, black, capturer, opposingPairs, fixedOpposingPairs), multiplicity) <- M.toAscList grouped
  ]
  where
    grouped =
      M.fromListWith
        (+)
        [ ((white, black, capturer, opposingPairs, fixedOpposingPairs), 1)
        | encoded <- [0 .. (3 :: Int) ^ (6 :: Int) - 1]
        , let assignment = digits6 encoded
        , kind /= EnPassantTargetFile
            || ( assignment !! 0 == emptySquare
                   && assignment !! 1 == emptySquare
                   && assignment !! 2 == whitePawn
               )
        , kind /= EnPassantCapturerFile || assignment !! 2 == blackPawn
        , let white = length (filter (== whitePawn) assignment)
        , let black = length (filter (== blackPawn) assignment)
        , let capturer =
                kind == EnPassantAdjacentFile
                  && assignment !! 2 == blackPawn
        , let occupied = filter ((/= emptySquare) . snd) (zip [0 :: Int ..] assignment)
        , let opposingPairRanks =
                [ (lowerRank, upperRank)
                | ((lowerRank, lower), (upperRank, upper)) <- zip occupied (drop 1 occupied)
                , lower == whitePawn
                , upper == blackPawn
                ]
        , let opposingPairs = length opposingPairRanks
        , let fixedOpposingPairs =
                length
                  [ ()
                  | (lowerRank, upperRank) <- opposingPairRanks
                  , lowerRank == 2 || upperRank == 2
                  ]
        ]

ordinaryOptions, targetOptions, adjacentOptions, capturerOptions :: [FileOption]
ordinaryOptions = fileOptions OrdinaryFile
targetOptions = fileOptions EnPassantTargetFile
adjacentOptions = fileOptions EnPassantAdjacentFile
capturerOptions = fileOptions EnPassantCapturerFile

zeroPawnKey :: PawnKey
zeroPawnKey = PawnKey 0 0 0 0 0 0 0 0 0

stackingCaptureCost :: Bool -> Int -> Int
stackingCaptureCost isEdge pawns
  | isEdge = pawns * (pawns - 1) `div` 2
  | otherwise = pawns * pawns `div` 4

extendPawnKey :: Bool -> PawnKey -> FileOption -> Maybe PawnKey
extendPawnKey isEdge key option
  | white' > 8 || black' > 8 = Nothing
  | otherwise =
      Just
        PawnKey
          { pawnWhite = white'
          , pawnBlack = black'
          , pawnWhiteEdge =
              pawnWhiteEdge key
                + if isEdge then optionWhite option else 0
          , pawnBlackEdge =
              pawnBlackEdge key
                + if isEdge then optionBlack option else 0
          , pawnWhiteMissing = pawnWhiteMissing key + fromEnum (optionWhite option == 0)
          , pawnBlackMissing = pawnBlackMissing key + fromEnum (optionBlack option == 0)
          , pawnWhiteCaptures =
              pawnWhiteCaptures key
                + stackingCaptureCost isEdge (optionWhite option)
          , pawnBlackCaptures =
              pawnBlackCaptures key
                + stackingCaptureCost isEdge (optionBlack option)
          , pawnOpposedFiles =
              pawnOpposedFiles key + fromEnum (optionOpposed option)
          }
  where
    white' = pawnWhite key + optionWhite option
    black' = pawnBlack key + optionBlack option

advanceOrdinaryFile :: PawnTable -> Int -> PawnTable
advanceOrdinaryFile table file =
  M.fromListWith
    (+)
    [ (nextKey, count * optionMultiplicity option)
    | (key, count) <- M.toList table
    , option <- ordinaryOptions
    , Just nextKey <- [extendPawnKey (file == 0 || file == 7) key option]
    ]

stripPawnTable :: PawnTable
stripPawnTable = foldl' advanceOrdinaryFile (M.singleton zeroPawnKey 1) [0 .. 7]

unitWitnessCounts :: WitnessCounts
unitWitnessCounts = WitnessCounts 1 0 0 0 0 0 0 0 0

addWitnessCounts :: WitnessCounts -> WitnessCounts -> WitnessCounts
addWitnessCounts
  (WitnessCounts a0 a1 a2 a3 a4 a5 a6 a7 a8)
  (WitnessCounts b0 b1 b2 b3 b4 b5 b6 b7 b8) =
    WitnessCounts
      (a0 + b0)
      (a1 + b1)
      (a2 + b2)
      (a3 + b3)
      (a4 + b4)
      (a5 + b5)
      (a6 + b6)
      (a7 + b7)
      (a8 + b8)

extendWitnessCounts :: FileOption -> WitnessCounts -> WitnessCounts
extendWitnessCounts option =
  extendWitnessCountsByPairs (optionOpposingPairs option) option

extendWitnessCountsByPairs :: Int -> FileOption -> WitnessCounts -> WitnessCounts
extendWitnessCountsByPairs pairCount option (WitnessCounts a0 a1 a2 a3 a4 a5 a6 a7 a8) =
  WitnessCounts
    (scale a0)
    (scale (a1 + pairs * a0))
    (scale (a2 + pairs * a1))
    (scale (a3 + pairs * a2))
    (scale (a4 + pairs * a3))
    (scale (a5 + pairs * a4))
    (scale (a6 + pairs * a5))
    (scale (a7 + pairs * a6))
    (scale (a8 + pairs * a7))
  where
    multiplicity = optionMultiplicity option
    pairs = fromIntegral pairCount
    scale = (* multiplicity)

advanceOrdinaryWitnessFile :: WitnessPawnTable -> Int -> WitnessPawnTable
advanceOrdinaryWitnessFile table file =
  M.fromListWith
    addWitnessCounts
    [ (nextKey, extendWitnessCounts option counts)
    | (key, counts) <- M.toList table
    , option <- ordinaryOptions
    , Just nextKey <- [extendPawnKey (file == 0 || file == 7) key option]
    ]

{-# NOINLINE stripWitnessPawnTable #-}
stripWitnessPawnTable :: () -> WitnessPawnTable
stripWitnessPawnTable () =
  foldl'
    advanceOrdinaryWitnessFile
    (M.singleton zeroPawnKey unitWitnessCounts)
    [0 .. 7]

optionsForFile :: Int -> Int -> [FileOption]
optionsForFile target file
  | file == target = targetOptions
  | abs (file - target) == 1 = adjacentOptions
  | otherwise = ordinaryOptions

advanceEnPassantFile :: Int -> M.Map EnPassantPawnKey Integer -> Int -> M.Map EnPassantPawnKey Integer
advanceEnPassantFile target table file =
  M.fromListWith
    (+)
    [ ( EnPassantPawnKey nextKey (hasCapturer || optionHasCapturer option)
      , count * optionMultiplicity option
      )
    | (EnPassantPawnKey key hasCapturer, count) <- M.toList table
    , option <- optionsForFile target file
    , Just nextKey <- [extendPawnKey (file == 0 || file == 7) key option]
    ]

enPassantPawnTableForTarget :: Int -> PawnTable
enPassantPawnTableForTarget target =
  M.fromListWith
    (+)
    [ (key, count)
    | (EnPassantPawnKey key hasCapturer, count) <- M.toList final
    , hasCapturer
    ]
  where
    initial = M.singleton (EnPassantPawnKey zeroPawnKey False) 1
    final = foldl' (advanceEnPassantFile target) initial [0 .. 7]

enPassantPawnTable :: PawnTable
enPassantPawnTable =
  M.unionsWith (+) [enPassantPawnTableForTarget target | target <- [0 .. 7]]

emptySpecialFileSupport :: SpecialFileSupport
emptySpecialFileSupport = SpecialFileSupport False False False

specialFileSupport :: FileOption -> SpecialFileSupport
specialFileSupport option =
  SpecialFileSupport
    { supportHasCapturer = optionHasCapturer option
    , supportOpposed = optionOpposed option
    , supportFixedOpposed = optionFixedOpposingPairs option > 0
    }

trompEnPassantCapacity :: Int -> SpecialFileSupport -> SpecialFileSupport -> SpecialFileSupport -> Maybe Int
trompEnPassantCapacity totalOpposed target left right =
  case capacities of
    [] -> Nothing
    _ -> Just (maximum capacities)
  where
    capacity capturer =
      totalOpposed
        - fromEnum (supportOpposed target)
        - fromEnum (supportOpposed capturer)
        + fromEnum (supportFixedOpposed target)
        + fromEnum (supportFixedOpposed capturer)
    capacities =
      [ capacity capturer
      | capturer <- [left, right]
      , supportHasCapturer capturer
      ]

advanceTrompEnPassantSupportFile :: Int -> M.Map TrompEnPassantSupportKey Integer -> Int -> M.Map TrompEnPassantSupportKey Integer
advanceTrompEnPassantSupportFile target table file =
  M.fromListWith
    (+)
    [ ( updateSupport
          (TrompEnPassantSupportKey nextPawnKey targetSupport leftSupport rightSupport)
          option
      , count * optionMultiplicity option
      )
    | ( TrompEnPassantSupportKey pawnKey targetSupport leftSupport rightSupport
        , count
        ) <- M.toList table
    , option <- optionsForFile target file
    , Just nextPawnKey <- [extendPawnKey (file == 0 || file == 7) pawnKey option]
    ]
  where
    updateSupport key option
      | file == target = key {supportTargetFile = specialFileSupport option}
      | file == target - 1 = key {supportLeftFile = specialFileSupport option}
      | file == target + 1 = key {supportRightFile = specialFileSupport option}
      | otherwise = key

trompEnPassantSupportPawnTableForTarget :: Int -> PawnTable
trompEnPassantSupportPawnTableForTarget target =
  foldl' advanceOrdinaryFile specialTable ordinaryFiles
  where
    specialFiles =
      [ file
      | file <- [target - 1, target, target + 1]
      , file >= 0
      , file < 8
      ]
    ordinaryFiles = [file | file <- [0 .. 7], file `notElem` specialFiles]
    initial =
      M.singleton
        ( TrompEnPassantSupportKey
            zeroPawnKey
            emptySpecialFileSupport
            emptySpecialFileSupport
            emptySpecialFileSupport
        )
        1
    specialStates =
      foldl'
        (advanceTrompEnPassantSupportFile target)
        initial
        specialFiles
    specialTable =
      M.fromListWith
        (+)
        [ (pawnKey {pawnOpposedFiles = capacity}, count)
        | ( TrompEnPassantSupportKey pawnKey targetSupport leftSupport rightSupport
            , count
            ) <- M.toList specialStates
        , Just capacity <-
            [ trompEnPassantCapacity
                (pawnOpposedFiles pawnKey)
                targetSupport
                leftSupport
                rightSupport
            ]
        ]

{-# NOINLINE trompEnPassantSupportPawnTable #-}
trompEnPassantSupportPawnTable :: () -> PawnTable
trompEnPassantSupportPawnTable () =
  M.unionsWith
    (+)
    [trompEnPassantSupportPawnTableForTarget target | target <- [0 .. 7]]

advanceEnPassantWitnessFile :: Int -> WitnessEnPassantPawnTable -> Int -> WitnessEnPassantPawnTable
advanceEnPassantWitnessFile target table file =
  M.fromListWith
    addWitnessCounts
    [ ( EnPassantPawnKey nextKey (hasCapturer || optionHasCapturer option)
      , extendWitnessCounts option counts
      )
    | (EnPassantPawnKey key hasCapturer, counts) <- M.toList table
    , option <- optionsForFile target file
    , Just nextKey <- [extendPawnKey (file == 0 || file == 7) key option]
    ]

enPassantWitnessPawnTableForTarget :: Int -> WitnessPawnTable
enPassantWitnessPawnTableForTarget target =
  M.fromListWith
    addWitnessCounts
    [ (key, counts)
    | (EnPassantPawnKey key hasCapturer, counts) <- M.toList final
    , hasCapturer
    ]
  where
    initial = M.singleton (EnPassantPawnKey zeroPawnKey False) unitWitnessCounts
    final = foldl' (advanceEnPassantWitnessFile target) initial [0 .. 7]

{-# NOINLINE enPassantWitnessPawnTable #-}
enPassantWitnessPawnTable :: () -> WitnessPawnTable
enPassantWitnessPawnTable () =
  M.unionsWith
    addWitnessCounts
    [enPassantWitnessPawnTableForTarget target | target <- [0 .. 7]]

advanceTrompEnPassantWitnessFile :: Int -> Int -> WitnessPawnTable -> Int -> WitnessPawnTable
advanceTrompEnPassantWitnessFile target capturer table file =
  M.fromListWith
    addWitnessCounts
    [ ( nextKey
      , extendWitnessCountsByPairs
          ( if file == target || file == capturer
              then optionFixedOpposingPairs option
              else optionOpposingPairs option
          )
          option
          counts
      )
    | (key, counts) <- M.toList table
    , option <-
        if file == target
          then targetOptions
          else
            if file == capturer
              then capturerOptions
              else ordinaryOptions
    , Just nextKey <- [extendPawnKey (file == 0 || file == 7) key option]
    ]

trompEnPassantWitnessPawnTableForPair :: Int -> Int -> WitnessPawnTable
trompEnPassantWitnessPawnTableForPair target capturer =
  foldl'
    (advanceTrompEnPassantWitnessFile target capturer)
    (M.singleton zeroPawnKey unitWitnessCounts)
    [0 .. 7]

{-# NOINLINE trompEnPassantWitnessPawnTable #-}
trompEnPassantWitnessPawnTable :: () -> WitnessPawnTable
trompEnPassantWitnessPawnTable () =
  M.unionsWith
    addWitnessCounts
    [ trompEnPassantWitnessPawnTableForPair target capturer
    | target <- [0 .. 7]
    , capturer <- [target - 1, target + 1]
    , capturer >= 0
    , capturer < 8
    ]

projectMaterial :: PawnTable -> MaterialPawnTable
projectMaterial table =
  M.fromListWith
    (+)
    [ ( MaterialPawnKey
          (pawnWhite key)
          (pawnBlack key)
          (pawnWhiteMissing key)
          (pawnBlackMissing key)
          (pawnWhiteCaptures key)
          (pawnBlackCaptures key)
          (pawnOpposedFiles key)
      , count
      )
    | (key, count) <- M.toList table
    ]

projectOpposedFiles :: PawnTable -> OpposedFilePawnTable
projectOpposedFiles table =
  M.fromListWith
    (+)
    [ ((pawnWhite key, pawnBlack key, pawnOpposedFiles key), count)
    | (key, count) <- M.toList table
    ]

projectWitnessMaterial :: WitnessPawnTable -> WitnessMaterialPawnTable
projectWitnessMaterial table =
  M.fromListWith
    addWitnessCounts
    [ ( MaterialPawnKey
          (pawnWhite key)
          (pawnBlack key)
          (pawnWhiteMissing key)
          (pawnBlackMissing key)
          (pawnWhiteCaptures key)
          (pawnBlackCaptures key)
          (pawnOpposedFiles key)
      , counts
      )
    | (key, counts) <- M.toList table
    ]

factorial :: Int -> Integer
factorial n = product [1 .. fromIntegral n]

fallingPower :: Int -> Int -> Integer
fallingPower n k
  | k < 0 || k > n = 0
  | otherwise = product [fromIntegral (n - k + 1) .. fromIntegral n]

minimumRequiredOpposedFiles :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Maybe Int
minimumRequiredOpposedFiles whitePawns blackPawns whitePromotions blackPromotions whitePieces blackPieces whiteFixedPieces blackFixedPieces
  | captures < 0 = Nothing
  | whiteResidualPawnTokens < 0 || blackResidualPawnTokens < 0 = Nothing
  | whiteUnopposedCapacity < 0 || blackUnopposedCapacity < 0 = Nothing
  | whiteRequirement /= blackRequirement = error "color-reversed opposed-file requirements diverged"
  | otherwise = Just whiteRequirement
  where
    captures =
      32
        - whitePawns
        - blackPawns
        - whitePieces
        - blackPieces
        - whiteFixedPieces
        - blackFixedPieces
    whiteResidualPawnTokens = 8 - whitePawns - whitePromotions
    blackResidualPawnTokens = 8 - blackPawns - blackPromotions
    whiteUnopposedCapacity = blackResidualPawnTokens + captures - whitePromotions
    blackUnopposedCapacity = whiteResidualPawnTokens + captures - blackPromotions
    whiteRequirement = max 0 (whitePawns - whiteUnopposedCapacity)
    blackRequirement = max 0 (blackPawns - blackUnopposedCapacity)

minimumCapturesForNonOpposedFiles :: Int -> Int
minimumCapturesForNonOpposedFiles opposedFiles
  | opposedFiles < 0 || opposedFiles > 8 = error "opposed-file count must lie between 0 and 8"
  | otherwise = (8 - opposedFiles + 1) `div` 2

fixedPieceCount :: Int -> Int
fixedPieceCount fixedRooks = fixedRooks + fromEnum (fixedRooks > 0)

fixedRookMultiplier :: Int -> Integer
fixedRookMultiplier 0 = 1
fixedRookMultiplier 1 = 2
fixedRookMultiplier 2 = 1
fixedRookMultiplier _ = error "fixed rook count must be 0, 1, or 2"

visiblePromotionPolynomial :: Int -> Int -> Polynomial
visiblePromotionPolynomial promotions fixedRooks =
  M.fromListWith
    (+)
    [ (pieces, 1 % denominatorProduct)
    | queens <- [0 .. 1 + promotions]
    , rooks <- [0 .. 2 - fixedRooks + promotions]
    , bishops <- [0 .. 2 + promotions]
    , knights <- [0 .. 2 + promotions]
    , let queenPromotions = max 0 (queens - 1)
    , let rookPromotions = max 0 (rooks - (2 - fixedRooks))
    , let bishopPromotions = max 0 (bishops - 2)
    , let knightPromotions = max 0 (knights - 2)
    , queenPromotions + rookPromotions + bishopPromotions + knightPromotions
        == promotions
    , let pieces =
            1
              - fromEnum (fixedRooks > 0)
              + queens
              + rooks
              + bishops
              + knights
    , let denominatorProduct =
            factorial queens
              * factorial rooks
              * factorial bishops
              * factorial knights
    ]

promotionPolynomials :: M.Map (Int, Int) Polynomial
promotionPolynomials =
  M.fromList
    [ ((promotions, fixedRooks), visiblePromotionPolynomial promotions fixedRooks)
    | promotions <- [0 .. 8]
    , fixedRooks <- [0 .. 2]
    ]

pawnCountPromotionPolynomial :: Int -> Int -> Polynomial
pawnCountPromotionPolynomial pawns fixedRooks =
  M.unionsWith
    (+)
    [ promotionPolynomials M.! (promotions, fixedRooks)
    | promotions <- [0 .. 8 - pawns]
    ]

pawnCountBudgetNonPawnArrangementCount :: Int -> Int -> Int -> Int -> Int -> Integer
pawnCountBudgetNonPawnArrangementCount reserved whiteFixedRooks blackFixedRooks white black
  | denominator total /= 1 = error "pawn-count budget arrangement count is not integral"
  | otherwise = numerator total
  where
    fixedPieces = fixedPieceCount whiteFixedRooks + fixedPieceCount blackFixedRooks
    openSquares = 64 - white - black - reserved - fixedPieces
    whitePolynomial = pawnCountPromotionPolynomial white whiteFixedRooks
    blackPolynomial = pawnCountPromotionPolynomial black blackFixedRooks
    total =
      sum
        [ fromIntegral (fallingPower openSquares (whitePieces + blackPieces))
            * whiteCoefficient
            * blackCoefficient
        | (whitePieces, whiteCoefficient) <- M.toList whitePolynomial
        , (blackPieces, blackCoefficient) <- M.toList blackPolynomial
        ]

pawnCountBudgetNonPawnArrangementCountWithCaptureFloor :: Int -> Int -> Int -> Int -> Int -> Int -> Integer
pawnCountBudgetNonPawnArrangementCountWithCaptureFloor reserved whiteFixedRooks blackFixedRooks minimumCaptures white black
  | minimumCaptures < 0 = error "minimum capture count must be nonnegative"
  | denominator total /= 1 = error "capture-floor arrangement count is not integral"
  | otherwise = numerator total
  where
    fixedPieces = fixedPieceCount whiteFixedRooks + fixedPieceCount blackFixedRooks
    openSquares = 64 - white - black - reserved - fixedPieces
    maximumNonPawns = 32 - white - black - fixedPieces - minimumCaptures
    whitePolynomial = pawnCountPromotionPolynomial white whiteFixedRooks
    blackPolynomial = pawnCountPromotionPolynomial black blackFixedRooks
    total =
      sum
        [ fromIntegral (fallingPower openSquares (whitePieces + blackPieces))
            * whiteCoefficient
            * blackCoefficient
        | (whitePieces, whiteCoefficient) <- M.toList whitePolynomial
        , (blackPieces, blackCoefficient) <- M.toList blackPolynomial
        , whitePieces + blackPieces <= maximumNonPawns
        ]

rawStripPawnCount :: Int -> Int -> Integer
rawStripPawnCount white black = choose 48 white * choose (48 - white) black

pawnCountBudgetBoundForFixedRooks :: Int -> (Int -> Int -> Integer) -> Int -> Int -> Integer
pawnCountBudgetBoundForFixedRooks reserved pawnCount whiteFixedRooks blackFixedRooks =
  sum
    [ pawnCount white black
        * pawnCountBudgetNonPawnArrangementCount
          reserved
          whiteFixedRooks
          blackFixedRooks
          white
          black
    | white <- [0 .. 8]
    , black <- [0 .. 8]
    ]

castlingAnnotatedPawnCountBudgetBound :: Int -> (Int -> Int -> Integer) -> Integer
castlingAnnotatedPawnCountBudgetBound reserved pawnCount =
  sum
    [ fixedRookMultiplier whiteFixedRooks
        * fixedRookMultiplier blackFixedRooks
        * pawnCountBudgetBoundForFixedRooks
          reserved
          pawnCount
          whiteFixedRooks
          blackFixedRooks
    | whiteFixedRooks <- [0 .. 2]
    , blackFixedRooks <- [0 .. 2]
    ]

opposedFileCaptureBoundForFixedRooks :: Int -> OpposedFilePawnTable -> Int -> Int -> Integer
opposedFileCaptureBoundForFixedRooks reserved table whiteFixedRooks blackFixedRooks =
  sum
    [ count
        * pawnCountBudgetNonPawnArrangementCountWithCaptureFloor
          reserved
          whiteFixedRooks
          blackFixedRooks
          (minimumCapturesForNonOpposedFiles opposedFiles)
          white
          black
    | ((white, black, opposedFiles), count) <- M.toList table
    ]

castlingAnnotatedOpposedFileCaptureBound :: Int -> OpposedFilePawnTable -> Integer
castlingAnnotatedOpposedFileCaptureBound reserved table =
  sum
    [ fixedRookMultiplier whiteFixedRooks
        * fixedRookMultiplier blackFixedRooks
        * opposedFileCaptureBoundForFixedRooks
          reserved
          table
          whiteFixedRooks
          blackFixedRooks
    | whiteFixedRooks <- [0 .. 2]
    , blackFixedRooks <- [0 .. 2]
    ]

nonPawnArrangementTermsWithPolicy :: DirectConstraintPolicy -> Int -> Int -> Int -> Int -> Int -> MaterialPawnKey -> [(Int, Rational)]
nonPawnArrangementTermsWithPolicy policy reserved whiteFixedRooks blackFixedRooks whitePromotions blackPromotions key
  | whiteCapturedPawns < 0 || blackCapturedPawns < 0 = []
  | whiteCap < 0 || blackCap < 0 || totalCap < 0 || openSquares < 0 = []
  | otherwise =
      [ ( requiredOpposedFiles
        , fromIntegral (fallingPower openSquares (whitePieces + blackPieces))
            * whiteCoefficient
            * blackCoefficient
        )
      | (whitePieces, whiteCoefficient) <- M.toList whitePolynomial
      , whitePieces <= whiteCap
      , (blackPieces, blackCoefficient) <- M.toList blackPolynomial
      , blackPieces <= blackCap
      , whitePieces + blackPieces <= totalCap
      , Just requiredOpposedFiles <-
          [ minimumRequiredOpposedFiles
              white
              black
              whitePromotions
              blackPromotions
              whitePieces
              blackPieces
              whiteFixedPieces
              blackFixedPieces
          ]
      , materialOpposedFiles key >= requiredOpposedFiles
      ]
  where
    white = materialWhite key
    black = materialBlack key
    whiteCapturedPawns = 8 - white - whitePromotions
    blackCapturedPawns = 8 - black - blackPromotions
    whiteStackingCaptures =
      if useStackingCaptureCosts policy then materialWhiteCaptures key else 0
    blackStackingCaptures =
      if useStackingCaptureCosts policy then materialBlackCaptures key else 0
    whiteAbsenceCaptures =
      if useMissingFileCaptureCosts policy
        then max 0 (materialWhiteMissing key - whiteCapturedPawns - whitePromotions)
        else 0
    blackAbsenceCaptures =
      if useMissingFileCaptureCosts policy
        then max 0 (materialBlackMissing key - blackCapturedPawns - blackPromotions)
        else 0
    whitePawnCaptures = max whiteStackingCaptures whiteAbsenceCaptures
    blackPawnCaptures = max blackStackingCaptures blackAbsenceCaptures
    whiteFixedPieces = fixedPieceCount whiteFixedRooks
    blackFixedPieces = fixedPieceCount blackFixedRooks
    fixedPieces = whiteFixedPieces + blackFixedPieces
    whiteCap = 16 - white - blackPawnCaptures - whiteFixedPieces
    blackCap = 16 - black - whitePawnCaptures - blackFixedPieces
    totalCaptureConsumption =
      max
        (whitePawnCaptures + blackPawnCaptures)
        ( if useNonOpposedFileCaptureFloor policy
            then minimumCapturesForNonOpposedFiles (materialOpposedFiles key)
            else 0
        )
    totalCap = 32 - white - black - totalCaptureConsumption - fixedPieces
    openSquares = 64 - white - black - reserved - fixedPieces
    whitePolynomial = promotionPolynomials M.! (whitePromotions, whiteFixedRooks)
    blackPolynomial = promotionPolynomials M.! (blackPromotions, blackFixedRooks)

nonPawnArrangementTerms :: Int -> Int -> Int -> Int -> Int -> MaterialPawnKey -> [(Int, Rational)]
nonPawnArrangementTerms = nonPawnArrangementTermsWithPolicy directConstraintPolicy

nonPawnArrangementCountWithPolicy :: DirectConstraintPolicy -> Int -> Int -> Int -> Int -> Int -> MaterialPawnKey -> Integer
nonPawnArrangementCountWithPolicy policy reserved whiteFixedRooks blackFixedRooks whitePromotions blackPromotions key
  | denominator total /= 1 = error "non-pawn arrangement count is not integral"
  | otherwise = numerator total
  where
    total =
      sum
        ( map
            snd
            ( nonPawnArrangementTermsWithPolicy
                policy
                reserved
                whiteFixedRooks
                blackFixedRooks
                whitePromotions
                blackPromotions
                key
            )
        )

nonPawnArrangementCount :: Int -> Int -> Int -> Int -> Int -> MaterialPawnKey -> Integer
nonPawnArrangementCount = nonPawnArrangementCountWithPolicy directConstraintPolicy

-- Original type limits cover all no-promotion histories, but do not exclude
-- replacement promotions or require opposite-square-color bishop pairs.
noPromotionDiagramCounts :: OpposedFilePawnTable -> M.Map Int Integer
noPromotionDiagramCounts table = M.map integral terms
  where
    original = M.toList (promotionPolynomials M.! (0, 0))
    terms = M.fromListWith (+)
      [ (men, fromIntegral (ways * fallingPower (64 - white - black) (i + j)) * a * b)
      | ((white, black, opposed), ways) <- M.toList table
      , (i, a) <- original
      , (j, b) <- original
      , let men = white + black + i + j
      , Just required <- [minimumRequiredOpposedFiles white black 0 0 i j 0 0]
      , opposed >= required
      ]
    integral value
      | denominator value == 1 = numerator value
      | otherwise = error "no-promotion diagram count is not integral"

checkNoPromotionDiagramCounts :: IO ()
checkNoPromotionDiagramCounts = do
  let original = promotionPolynomials M.! (0, 0)
      multiply a b = M.fromListWith (+)
        [(i+j, x*y) | (i,x) <- M.toList a, (j,y) <- M.toList b]
      expected = foldl' multiply (M.singleton 1 1)
        (M.fromList [(0,1),(1,1)] : replicate 3 (M.fromList [(0,1),(1,1),(2,1%2)]))
  check "no-promotion material polynomial" (original == expected)
  mapM_ (\(white,black,opposed) ->
    check "no-promotion specialization agrees with existing material kernel"
      (sum (noPromotionDiagramCounts (M.singleton (white,black,opposed) 1))
        == nonPawnArrangementCountWithPolicy trompConstraintPolicy 0 0 0 0 0
          (MaterialPawnKey white black 0 0 0 0 opposed)))
    [(w,b,o) | w <- [0..8], b <- [0..8], o <- [0..8]]
  check "two kings specialization"
    (M.lookup 2 (noPromotionDiagramCounts (M.singleton (0,0,0) 1)) == Just (64*63))
  check "full inventory and eight opposed files"
    (M.lookup 32 (noPromotionDiagramCounts (M.singleton (8,8,8) (15^(8 :: Int))))
      == Just (15^(8 :: Int) * fallingPower 48 16 `div` 64))

-- Gourion, pospieceaprespion.m at 9734a7918af8d911661dae6f3ebc737bad55886d.
-- Balanced free-square colors maximize these bishop weights. This is an
-- upper estimate, not an exact placement count for a particular pawn board.
gourionBishopWeight :: Int -> Int -> Int -> Integer
gourionBishopWeight free white black
  | white == 2 && black == 2 = pair free * pair (free-2)
  | white == 2 = pair free * choose (free-2) black
  | black == 2 = pair free * choose (free-2) white
  | otherwise = choose free white * choose (free-white) black
  where
    pair n = fromIntegral n * fromIntegral n `div` 4

gourionNonPawnWeights :: M.Map (Int, Int, Int) Integer
gourionNonPawnWeights = M.map integral terms
  where
    withoutBishops = M.toList $ M.fromListWith (+)
      [(1+queen+rooks+knights, 1 % (factorial rooks * factorial knights))
      | queen <- [0..1], rooks <- [0..2], knights <- [0..2]]
    terms = M.fromListWith (+)
      [ ((free,i+whiteBishops,j+blackBishops),
          fromIntegral (gourionBishopWeight free whiteBishops blackBishops
            * fallingPower (free-whiteBishops-blackBishops) (i+j)) * a * b)
      | free <- [48..64]
      , whiteBishops <- [0..2], blackBishops <- [0..2]
      , (i,a) <- withoutBishops, (j,b) <- withoutBishops
      ]
    integral value
      | denominator value == 1 = numerator value
      | otherwise = error "Gourion non-pawn weight is not integral"

gourionWeightedDiagramBounds :: OpposedFilePawnTable -> M.Map Int Integer
gourionWeightedDiagramBounds table = M.fromListWith (+)
  [ (men, ways * (gourionNonPawnWeights M.! (64-white-black,i,j)))
  | ((white,black,opposed),ways) <- M.toList table
  , i <- [1..8], j <- [1..8]
  , let men = white+black+i+j
  , men >= 24
  , Just required <- [minimumRequiredOpposedFiles white black 0 0 i j 0 0]
  , opposed >= required
  ]

-- Exact evaluations of the two small class examples in Gourion, Sections 3.3-3.5.
-- The capture-class recurrence below also reconstructs the 27-30-men cases.
gourionSmallClassBounds :: M.Map Int Integer
gourionSmallClassBounds = M.fromList
  [ (32, 15^(8 :: Int) * weight 48 8 8)
  , (31, 2 * (22*6*15^(7 :: Int)*weight 49 8 8
           + (15^(8 :: Int)+28*6*20*15^(6 :: Int))*weight 48 7 8))
  ]
  where
    weight free i j = gourionNonPawnWeights M.! (free,i,j)

type GourionMaterial = (Int, Int, Int, Int)
type GourionClass = Word64

-- A leading one records each word's length, followed by its color bits.
-- Six pawns need seven bits; eight files therefore fit in 56 bits.
gourionFileCode :: [Int] -> Word64
gourionFileCode = foldl' (\code pawn -> 2*code + fromIntegral (pawn-whitePawn)) 1

gourionPack :: [[Int]] -> GourionClass
gourionPack = foldr (\file rest -> gourionFileCode file .|. shiftL rest 7) 0

gourionUnpack :: GourionClass -> [[Int]]
gourionUnpack 0 = []
gourionUnpack code = reverse (word (code .&. 127)) : gourionUnpack (shiftR code 7)
  where
    word 0 = error "invalid packed file"
    word 1 = []
    word x = (whitePawn + fromIntegral (x .&. 1)) : word (shiftR x 1)

gourionReflect :: GourionClass -> GourionClass
gourionReflect = gourionPack . reverse . gourionUnpack

-- Files run a to h; unlike the MATLAB encoding, colors run bottom to top.
-- These are abstract captures: rank feasibility and non-pawn geometry are absent.
gourionCaptureChildren :: GourionMaterial -> GourionClass -> [(GourionMaterial, GourionClass)]
gourionCaptureChildren (i,j,w,b) code = concat
  [ [(pieceMaterial,gourionPack next) | pieces > 1, next <- board : pawnTakesPiece attacker]
    ++ [(pawnMaterial,gourionPack next) | pawns > 0,
          next <- pieceTakesPawn victim ++ pawnTakesPawn attacker victim]
  | (victim,attacker,pieces,pawns,pieceMaterial,pawnMaterial) <-
      [(whitePawn,blackPawn,i,w,(i-1,j,w,b),(i,j,w-1,b)),
       (blackPawn,whitePawn,j,b,(i,j-1,w,b),(i,j,w,b-1))]
  ]
  where
    board = gourionUnpack code
    replace f file xs = take f xs ++ [file] ++ drop (f+1) xs
    remove k file = take k file ++ drop (k+1) file
    occurrences color = [(f,k) | (f,file) <- zip [0..] board,
      (k,pawn) <- zip [0..] file, pawn == color]
    adjacent f = filter (\g -> 0 <= g && g < 8) [f-1,f+1]
    departure f k = replace f (remove k (board !! f)) board
    pieceTakesPawn victim = [departure f k | (f,k) <- occurrences victim]
    pawnTakesPiece attacker =
      [ replace g (take l file ++ [attacker] ++ drop l file) (departure f k)
      | (f,k) <- occurrences attacker, g <- adjacent f
      , let file = board !! g, length file < 6, l <- [0..length file]]
    pawnTakesPawn attacker victim =
      [ replace g (take l file ++ [attacker] ++ drop (l+1) file) (departure f k)
      | (f,k) <- occurrences attacker, g <- adjacent f
      , let file = board !! g, (l,pawn) <- zip [0..] file, pawn == victim]

-- Bounded reproduction of the root and its first four capture layers only.
gourionCaptureLayers :: [M.Map GourionMaterial (S.Set GourionClass)]
gourionCaptureLayers = take 5 $ iterate advance
  (M.singleton (8,8,8,8) (S.singleton (gourionPack (replicate 8 [whitePawn,blackPawn]))))
  where
    advance layer = M.fromListWith S.union
      [(material,S.singleton child)
      | (parent,classes) <- M.toList layer, board <- S.toList classes
      , (material,child) <- gourionCaptureChildren parent board]

-- Compute one child material at a time rather than retaining the entire fifth
-- layer. This is the same union as advance, partitioned by the child key.
-- Deduplicate one stream so overlapping predecessor child sets are not all live.
-- Traverse entries once: repeated lookups retain already-consumed parent sets.
gourionMaterialClasses :: M.Map GourionMaterial (S.Set GourionClass)
  -> GourionMaterial -> S.Set GourionClass
gourionMaterialClasses parents material@(i,j,w,b) = S.fromList
  [child
  | (parent,classes) <- M.toAscList parents
  , parent `elem` [(i+1,j,w,b),(i,j+1,w,b),(i,j,w+1,b),(i,j,w,b+1)]
  , board <- S.toList classes
  , (key,child) <- gourionCaptureChildren parent board, key == material]

gourionClassPawnCounts :: M.Map GourionMaterial (S.Set GourionClass) -> M.Map GourionMaterial Integer
gourionClassPawnCounts = M.map (S.foldl' add 0)
  where
    add total code = total + product (map (choose 6 . length) (gourionUnpack code))

gourionClassBound :: M.Map GourionMaterial Integer -> Integer
gourionClassBound = M.foldlWithKey' (\total (i,j,w,b) ways ->
  total + ways * (gourionNonPawnWeights M.! (64-w-b,i,j))) 0

gourionMaterialPawnCount :: OpposedFilePawnTable -> GourionMaterial -> Integer
gourionMaterialPawnCount table (i,j,w,b) = sum
  [ways | ((white,black,opposed),ways) <- M.toList table, white == w, black == b
  , opposed >= max 0 (w+b-8-(32-i-j-w-b))]

gourionClassOpposed :: GourionClass -> Int
gourionClassOpposed = length . filter (\file ->
  or [pawn == whitePawn && blackPawn `elem` drop (k+1) file
     | (k,pawn) <- zip [0..] file]) . gourionUnpack

pawnOriginFeasible :: Bool -> [(Int,Int)] -> Bool
pawnOriginFeasible black squares =
  not (any (\(shadow,threshold) ->
    length [() | (f,r) <- squares, f*6+r `elem` shadow] >= threshold)
    (X.obstructions 8 black))

-- A reduced acyclic recognizer for a set of eight file-color strings. Equal
-- suffix languages share a node; node zero accepts the completed board.
gourionLanguage :: S.Set GourionClass -> (Int, IM.IntMap (M.Map Word64 Int))
gourionLanguage classes = (root, table)
  where
    (root, table, _) = build classes IM.empty M.empty
    build suffixes nodes unique
      | suffixes == S.singleton 0 = (0, nodes, unique)
      | S.null suffixes || S.member 0 suffixes = error "invalid class language"
      | otherwise =
          let groups = M.fromListWith S.union
                [(xs .&. 127, S.singleton (shiftR xs 7)) | xs <- S.toList suffixes]
              add (arcs, current, known) word rest =
                case build rest current known of
                  (child, next, known') ->
                    let arcs' = M.insert word child arcs
                    -- A strict tuple alone leaves its fields deferred and can
                    -- retain every completed child's suffix set.
                    in arcs' `seq` next `seq` known' `seq` (arcs', next, known')
              (edges, ns, ids) = M.foldlWithKey' add (M.empty, nodes, unique) groups
          in case M.lookup edges ids of
              Just i -> (i, ns, ids)
              Nothing -> let i = IM.size ns + 1
                         in (i, IM.insert i edges ns, M.insert edges i ids)

gourionOriginDiagrams :: (X.Diagram, X.Diagram)
gourionOriginDiagrams = (X.failureDiagram 8 False, X.failureDiagram 8 True)

-- Product of the file-class recognizer and two Hall-failure BDDs. A path
-- specifies squares, not a matching or a capture history. EP is canonical:
-- White just moved to rank 4, and at least one adjacent Black pawn can capture.
gourionJointPawnCount :: Int -> S.Set GourionClass -> X.Branch -> Bool -> Integer
gourionJointPawnCount n classes
  | S.null classes = \_ _ -> 0
  | n < 3 || n > 8 || any (invalid . gourionUnpack) (S.toList classes) = error "invalid Gourion board"
  | otherwise = gourionJointLanguage n (gourionLanguage classes)
  where
    invalid board = length board /= n || any ((>n-2) . length) board
      || any (`notElem` [whitePawn,blackPawn]) (concat board)

gourionJointLanguage :: Int -> (Int, IM.IntMap (M.Map Word64 Int))
  -> X.Branch -> Bool -> Integer
gourionJointLanguage n (root,nodes)
  | root == -1 = \_ _ -> 0
  | otherwise = count
  where
    (squareRoot,squares) = GL.squareChoices (n-2) root
      (IM.map (map (\(word,child) -> (fromIntegral word,child)) . M.toList) nodes)
    count branch origins
      | X.Target t <- branch, n < 5 || t < 0 || t >= n = error "invalid Gourion EP target"
      | otherwise = sum
          [ways | ((language,a,b,cap),ways) <- M.toList final,
            language == 0, a == 0, b == 0, branch == X.Ordinary || cap]
      where
        (wd@(X.Diagram wr _),bd@(X.Diagram br _))
          | not origins = (X.Diagram 0 IM.empty, X.Diagram 0 IM.empty)
          | n == 8 = gourionOriginDiagrams
          | otherwise = (X.failureDiagram n False, X.failureDiagram n True)
        final = foldl' step (M.singleton (squareRoot,wr,br,False) 1) [0..n*(n-2)-1]
        step states level = M.foldlWithKey' advance M.empty states
          where
            (file,rank) = level `divMod` (n-2)
            allowed digit = case branch of
              X.Target t | file == t && rank < 2 -> digit == 0
                         | file == t && rank == 2 -> digit == 1
              _ -> True
            canCapture = case branch of
              X.Target t -> abs (file-t) == 1 && rank == 2
              _ -> False
            advance acc (language,a,b,cap) ways =
              foldl' add acc (squares IM.! language)
              where
                add dest (digit,child)
                  | not (allowed digit) || a' == 1 || b' == 1 = dest
                  | otherwise = M.insertWith (+)
                      (child,a',b',cap || (canCapture && digit == 2)) ways dest
                  where
                    a' = X.follow wd a level (digit == 1)
                    b' = X.follow bd b level (digit == 2)

data GourionWays = GourionWays !Integer !Integer

data SquareColorMode = IgnoreSquareColors | RetainSquareColors deriving (Eq, Show)

-- Count boards and all canonical EP targets together. A target is credited
-- to its left capturer if present, otherwise to its right capturer.
gourionJointTotals :: Int -> (Int,IM.IntMap (M.Map Word64 Int)) -> Bool -> (Integer,Integer)
gourionJointTotals n recognizer origins = IM.findWithDefault (0,0) 0
  (gourionJointTotalsBy IgnoreSquareColors n recognizer origins)

-- The scalar policy has one color bin, so it retains the original state size.
gourionJointTotalsBy :: SquareColorMode -> Int -> (Int,IM.IntMap (M.Map Word64 Int))
  -> Bool -> IM.IntMap (Integer,Integer)
gourionJointTotalsBy mode n (root,nodes) origins
  | n < 5 || n > 8 = error "invalid EP board size"
  | root == -1 = IM.empty
  | toInteger languageBase * toInteger wa * toInteger ba * 9 * toInteger colorBase
      > toInteger (maxBound :: Int) =
      error "Gourion product state exceeds Int capacity"
  | otherwise = IM.map (\(GourionWays boards targets) -> (boards,targets))
      (IM.foldlWithKey' finish IM.empty final)
  where
    (squareRoot,squares) = GL.squareChoices (n-2) root
      (IM.map (map (\(word,child) -> (fromIntegral word,child)) . M.toList) nodes)
    (wd@(X.Diagram wr wn),bd@(X.Diagram br bn))
      | not origins = (X.Diagram 0 IM.empty,X.Diagram 0 IM.empty)
      | n == 8 = gourionOriginDiagrams
      | otherwise = (X.failureDiagram n False,X.failureDiagram n True)
    extent table = if IM.null table then 2 else fst (IM.findMax table)+1
    languageBase = extent squares; wa = extent wn; ba = extent bn
    colorBase = if mode == IgnoreSquareColors then 1 else 1+(n*(n-2)+1) `div` 2
    encode language a b previous local light =
      (((language*wa+a)*ba+b)*9+previous*3+local)*colorBase+light
    decode key =
      let (uncolored,light) = key `divMod` colorBase
          (productKey,flags) = uncolored `divMod` 9
          (previous,local) = flags `divMod` 3
          (rest,b) = productKey `divMod` ba
          (language,a) = rest `divMod` wa
      in (language,a,b,previous,local,light)
    plus (GourionWays a e) (GourionWays b f) = GourionWays (a+b) (e+f)
    finish total key ways = case decode key of
      (0,0,0,_,_,light) -> IM.insertWith plus light ways total
      _ -> total
    final = foldl' step (IM.singleton (encode squareRoot wr br 0 1 0) (GourionWays 1 0))
      [0..n*(n-2)-1]
    step states level = IM.foldlWithKey' advance IM.empty states
      where
        rank = level `mod` (n-2)
        advance acc key (GourionWays boards targets) = foldl' add acc (squares IM.! language)
          where
            (language,a,b,previous,local,light) = decode key
            add dest (digit,child)
              | a' == 1 || b' == 1 = dest
              | otherwise = IM.insertWith plus (encode child a' b' previous' local' light')
                  (GourionWays boards (targets+fromIntegral hits*boards)) dest
              where
                a' = X.follow wd a level (digit == 1)
                b' = X.follow bd b level (digit == 2)
                -- Strip rank zero is board rank two; a2 is a light square.
                light' = light + fromEnum (mode == RetainSquareColors && digit /= 0
                  && even (level `div` (n-2)+rank))
                current
                  | rank < 2 = fromEnum (local == 1 && digit == 0)
                  | rank == 2 = if digit == 2 then 2 else fromEnum (local == 1 && digit == 1)
                  | otherwise = local
                end = rank == n-3
                -- At a file boundary: 1 means a target still needing a right
                -- capturer, and 2 means a Black pawn on the capture rank.
                hits | end = fromEnum (previous == 1 && current == 2)
                           + fromEnum (previous == 2 && current == 1)
                     | otherwise = 0
                previous' | not end = previous
                          | current == 1 && previous == 2 = 0
                          | otherwise = current
                local' = if end then 1 else current

-- Keep the ungrouped product as an independent small-board regression oracle.
gourionJointLanguageReference :: Int -> (Int, IM.IntMap (M.Map Word64 Int))
  -> X.Branch -> Bool -> Integer
gourionJointLanguageReference n (root,nodes)
  | root == -1 = \_ _ -> 0
  | otherwise = count
  where
    count branch origins
      | X.Target t <- branch, n < 5 || t < 0 || t >= n = error "invalid Gourion EP target"
      | otherwise = sum
          [ways | ((language,a,b,cap),ways) <- M.toList final,
            language == 0, a == 0, b == 0, branch == X.Ordinary || cap]
      where
        (wd@(X.Diagram wr _),bd@(X.Diagram br _))
          | not origins = (X.Diagram 0 IM.empty, X.Diagram 0 IM.empty)
          | n == 8 = gourionOriginDiagrams
          | otherwise = (X.failureDiagram n False, X.failureDiagram n True)
        final = foldl' step (M.singleton (root,wr,br,False) 1) [0..n-1]
        step states file = M.foldlWithKey' advance M.empty states
          where
            patterns = M.fromListWith (++)
              [(gourionFileCode word,[(wm,bm,cap)])
              | X.FilePattern wm bm _ _ _ cap <- X.filePatterns n branch file
              , let word = [p | r <- [0..n-3], (p,mask) <- [(whitePawn,wm),(blackPawn,bm)],
                                testBit mask r]]
            descend diagram i mask = foldl'
              (\j r -> X.follow diagram j (file*(n-2)+r) (testBit mask r)) i [0..n-3]
            advance acc (language,a,b,cap) ways = foldl' add acc
              [(child,wm,bm,capturer)
              | (word,child) <- M.toList (nodes IM.! language)
              , (wm,bm,capturer) <- M.findWithDefault [] word patterns]
              where
                add dest (child,wm,bm,capturer)
                  | a' == 1 || b' == 1 = dest
                  | otherwise = M.insertWith (+) (child,a',b',cap || capturer) ways dest
                  where
                    a' = descend wd a wm
                    b' = descend bd b bm

gourionSymbolicRecognizer :: Int -> GL.Arena -> (Int,IM.IntMap (M.Map Word64 Int))
gourionSymbolicRecognizer root arena = (root,IM.map
  (M.fromAscList . map (\(word,child) -> (fromIntegral word,child))) (GL.freeze root arena))

gourionSymbolicWords :: Int -> GL.Arena -> S.Set GourionClass
gourionSymbolicWords root arena = S.fromList (walk root)
  where
    table = GL.freeze root arena
    walk (-1) = []
    walk 0 = [0]
    walk i = [fromIntegral word .|. shiftL rest 7
      | (word,child) <- table IM.! i, rest <- walk child]

-- A loss of a White non-pawn is caused by Black; a Black loss by White.
-- Each predecessor contributes its unchanged language and all adjacent-file
-- transfers of that attacking color. Union counts final words, not histories.
gourionSymbolicChild :: M.Map (Int,Int) Int -> (Int,Int) -> GL.Arena -> (Int,GL.Arena)
gourionSymbolicChild parents (whiteLost,blackLost) = runState $ do
  children <- mapM (\(parent,color) -> case M.lookup parent parents of
    Nothing -> pure (-1)
    Just root -> GL.capture color root >>= GL.union root)
    [((whiteLost-1,blackLost),1),((whiteLost,blackLost-1),0)]
  foldM GL.union (-1) children

-- Share the material frontier and sibling-root compaction schedule with the
-- bounded explicit-enumeration regression, without retaining its class sets
-- during full regeneration.
advanceGourionSymbolicLayer :: Monad m
  => ((Int,Int) -> Int -> GL.Arena -> s -> m s)
  -> (M.Map (Int,Int) Int, GL.Arena, s) -> Int
  -> m (M.Map (Int,Int) Int, GL.Arena, s)
advanceGourionSymbolicLayer visit (parents,arena,rows) total = do
  let wanted = [(a,b) | a <- [0..7], b <- [0..7], a+b == total]
  (_,built,arena',rows') <- foldM (\(ps,done,current,counts) loss -> do
    let (root,expanded) = gourionSymbolicChild ps loss current
        combined = M.insert loss root (M.union ps done)
        (roots,shrunk) = GL.compact (M.elems combined) expanded
        renamed = M.fromAscList (zip (M.keys combined) roots)
        ps' = M.restrictKeys renamed (M.keysSet ps)
        done' = M.restrictKeys renamed (S.insert loss (M.keysSet done))
    counts' <- visit loss (renamed M.! loss) shrunk counts
    pure (ps',done',shrunk,counts')) (parents,M.empty,arena,rows) wanted
  let (roots,shrunk) = GL.compact (M.elems built) arena'
  pure (M.fromAscList (zip (M.keys built) roots),shrunk,rows')

loadGourionPrevious16 :: IO (M.Map GourionMaterial (Int,Integer,Integer,Integer))
loadGourionPrevious16 = do
  earlier <- readFile "publication/mcdonagh_exclusion_bounds.txt"
  sixth <- readFile "publication/gourion26_safe_bounds.txt"
  seventh <- readFile "publication/gourion25_all16_counts.txt"
  let ordinary = [(m,(size,raw,joint))
        | line <- lines earlier, [((m,size,raw,joint),"")] <- [reads line]
        , let (_,_,w,b) = m, w == 8 && b == 8]
      ep = M.fromList [(m,ways)
        | line <- lines earlier, [((m,_,ways),"")] <- [reads line :: [((GourionMaterial,Integer,Integer),String)]]]
      newer = [(m,(size,raw,joint,ways))
        | line <- lines sixth ++ lines seventh
        , [((m,size,raw,joint,ways),"")] <- [reads line]]
      rows = [(m,(size,raw,joint,ep M.! m)) | (m,(size,raw,joint)) <- ordinary] ++ newer
      result = M.fromList rows
  check "saved sixteen-pawn regressions cover exactly 36 disjoint materials"
    (length rows == 36 && M.keys result == [(i,j,8,8) | i <- [1..8], j <- [1..8], i+j >= 9])
  pure result

runGourionSymbolicPilot, runGourionAll16 :: IO ()
runGourionSymbolicPilot = runGourionSymbolic16 7
runGourionAll16 = runGourionSymbolic16 14

runGourionSymbolic16 :: Int -> IO ()
runGourionSymbolic16 maximumLoss = do
  expected <- loadGourionPrevious16
  generateGourionSymbolic16 maximumLoss expected
    ("publication/gourion_symbolic16_" ++ show maximumLoss ++ ".txt")

-- Historical checkpoints are optional regression inputs, not predecessors
-- required by the capture-language recurrence.
generateGourionSymbolic16 :: Int -> M.Map GourionMaterial (Int,Integer,Integer,Integer)
  -> FilePath -> IO ()
generateGourionSymbolic16 maximumLoss expected checkpoint = do
  hSetBuffering stdout LineBuffering
  check "symbolic sixteen-pawn range" (maximumLoss >= 0 && maximumLoss <= 14)
  checkGourionJointCounter
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
      q = keep ordinary; qep = keep ep
      render rows = unlines
        (["Exact Gourion/Hall sixteen-pawn counts through " ++ show maximumLoss ++ " non-pawn captures."
         ,"Columns: material, classes, class-only pawns, joint pawns, canonical EP."]
         ++ [show (m,size,raw,joint,ways) | (m,(size,raw,joint,ways)) <- M.toAscList rows])
      save rows = do
        writeFile (checkpoint ++ ".tmp") (render rows)
        renameFile (checkpoint ++ ".tmp") checkpoint
      countMaterial loss root arena rows = do
        let (a,b) = loss
            m = (8-a,8-b,8,8)
            size = GL.measure (const 1) root arena
            raw = GL.measure (choose 6 . GL.wordLength) root arena
            recognizer = gourionSymbolicRecognizer root arena
        putStrLn ("Symbolic material " ++ show m ++ ", nodes " ++ show (IM.size (snd recognizer)))
        if maximumLoss <= 7 && a+b <= 4 then check "symbolic complete class set equals the independent enumerator"
          (gourionSymbolicWords root arena == (gourionCaptureLayers !! (a+b)) M.! m)
          else pure ()
        let (rawCount,rawEp) = gourionJointTotals 8 recognizer False
        check "symbolic class measure agrees with ordinary rank choices" (rawCount == raw)
        (joint,ways) <- evaluate (gourionJointTotals 8 recognizer True)
        check "combined EP total has raw and per-board containment"
          (ways <= rawEp && ways <= 8*joint)
        let row = (fromInteger size,raw,joint,ways)
            rows' = M.insert m row rows
            components (s,r,h,e) = [toInteger s,r,h,e]
        check "symbolic material has a representable class count"
          (size > 0 && size <= fromIntegral (maxBound :: Int))
        check "symbolic count is contained in class and origin relaxations"
          (joint > 0 && joint <= raw && joint <= gourionMaterialPawnCount q m
            && ways > 0 && ways <= gourionMaterialPawnCount qep m)
        case M.lookup m expected of
          Just known -> check "symbolic count reproduces all saved components" (row == known)
          Nothing -> pure ()
        case M.lookup (8-b,8-a,8,8) rows' of
          Just (s,r,h,_) -> check "symbolic ordinary color/rank reversal" ((s,r,h) == (fromInteger size,raw,joint))
          Nothing -> pure ()
        check "capture-language counts contain their identity predecessors"
          (and [and (zipWith (<=) (components parent) (components row))
            | key <- [(9-a,8-b,8,8),(8-a,9-b,8,8)], Just parent <- [M.lookup key rows]])
        putStrLn ("Completed symbolic material " ++ show (m,row))
        save rows'
        performGC
        pure rows'
  rows <- foldGourionSymbolic16 maximumLoss countMaterial M.empty
  check "symbolic material coverage is complete for the requested range"
    (M.keys rows == [(i,j,8,8) | i <- [1..8], j <- [1..8], 16-i-j <= maximumLoss])
  putStrLn ("All symbolic checks passed for " ++ show (M.size rows) ++ " materials; previous reports unchanged.")

-- Both completion policies traverse the same capture-language frontier.
foldGourionSymbolic16 :: Int -> ((Int,Int) -> Int -> GL.Arena -> a -> IO a) -> a -> IO a
foldGourionSymbolic16 maximumLoss countMaterial initial = do
  check "symbolic sixteen-pawn range" (maximumLoss >= 0 && maximumLoss <= 14)
  let (initialRoot,initialArena) = runState
        (GL.singleton (replicate 8 (fromIntegral (gourionFileCode [whitePawn,blackPawn]))))
        (GL.emptyArena 6)
      advance frontier total = do
        (roots,shrunk,rows') <- advanceGourionSymbolicLayer countMaterial frontier total
        _ <- evaluate (GL.nodeCount shrunk)
        putStrLn ("Completed symbolic capture layer " ++ show (total,GL.nodeCount shrunk))
        pure (roots,shrunk,rows')
  rootRows <- countMaterial (0,0) initialRoot initialArena initial
  (_,_,rows) <- foldM advance (M.singleton (0,0) initialRoot,initialArena,rootRows) [1..maximumLoss]
  pure rows

-- Exact original-inventory weights used by our bound, not Gourion's balanced
-- bishop-square upper estimates. Rights pin home-square kings and rooks.
gourionInventoryWeight :: Int -> Int -> Int -> GourionMaterial -> Integer
gourionInventoryWeight reserved kw kb material@(_,_,w,b) = gourionCompletionWeight
  (FreeSquares (64-w-b-reserved-fixedPieceCount kw-fixedPieceCount kb)) kw kb material

data CompletionSquares = FreeSquares !Int | ColoredSquares !Int !Int deriving (Eq, Show)

-- Bishops are separated so the placement policy can require opposite colors.
-- All other inventory enumeration and exact factorial weights remain shared.
gourionNonBishopPolynomials :: M.Map Int Polynomial
gourionNonBishopPolynomials = M.fromList [(rights,M.fromListWith (+)
  [(1-fromEnum (rights > 0)+q+r-rights+n,1 % (factorial (r-rights)*factorial n))
  | q <- [0..1], r <- [rights..2], n <- [0..2]]) | rights <- [0..2]]

gourionCompletionWeight :: CompletionSquares -> Int -> Int -> GourionMaterial -> Integer
gourionCompletionWeight squares kw kb (i,j,_,_)
  | kw < 0 || kw > 2 || kb < 0 || kb > 2 = error "invalid fixed-rook count"
  | denominator value /= 1 = error "Gourion inventory weight is not integral"
  | otherwise = numerator value
  where
    fw = fixedPieceCount kw; fb = fixedPieceCount kb
    free = case squares of FreeSquares n -> n; ColoredSquares l d -> l+d
    bishops w b = case squares of
      FreeSquares n -> choose n w * choose (n-w) b
      ColoredSquares light dark -> sum
        [choose light lw * choose dark (w-lw)
          * choose (light-lw) lb * choose (dark-w+lw) (b-lb)
        | lw <- [0..w], w /= 2 || lw == 1, lb <- [0..b], b /= 2 || lb == 1]
    value = sum
      [fromIntegral (bishops w b * fallingPower (free-w-b) (i+j-fw-fb-w-b))
        * M.findWithDefault 0 (i-fw-w) (gourionNonBishopPolynomials M.! kw)
        * M.findWithDefault 0 (j-fb-b) (gourionNonBishopPolynomials M.! kb)
      | w <- [0..2], b <- [0..2]]

-- Rights bits select a-file (bit 0) and h-file (bit 1) rooks. On sixteen-pawn
-- diagrams bishops cannot be promoted. EP reserves one light and one dark square.
gourionColorInventoryWeight :: Int -> Int -> Int -> Int -> GourionMaterial -> Integer
gourionColorInventoryWeight reserved light mw mb material@(_,_,w,b)
  | w /= 8 || b /= 8 = error "bishop-color refinement requires sixteen pawns"
  | reserved `notElem` [0,2] || light < 0 || light > 16
      || mw < 0 || mw > 3 || mb < 0 || mb > 3 = error "invalid square-color inventory"
  | otherwise = gourionCompletionWeight (ColoredSquares freeLight freeDark)
      (popCount mw) (popCount mb) material
  where
    fixedLight = fromEnum (testBit mw 1) + fromEnum (mb /= 0) + fromEnum (testBit mb 0)
    fixedDark = fromEnum (mw /= 0) + fromEnum (testBit mw 0) + fromEnum (testBit mb 1)
    freeLight = 32-light-reserved `div` 2-fixedLight
    freeDark = 32-(w+b-light)-reserved `div` 2-fixedDark

gourionSubsetBoundsBy :: (key -> Int -> Int -> Integer) -> M.Map key Integer -> (Integer,Integer)
gourionSubsetBoundsBy completion counts = (weight False,weight True)
  where
    weight rights = sum [ways * completion key mw mb
      | (key,ways) <- M.toList counts, mw <- masks rights, mb <- masks rights]
    masks rights = if rights then [0..3] else [0]

gourionSafeSubsetBounds :: Int -> M.Map GourionMaterial Integer -> (Integer,Integer)
gourionSafeSubsetBounds reserved = gourionSubsetBoundsBy
  (\material mw mb -> gourionInventoryWeight reserved (popCount mw) (popCount mb) material)
  . M.filterWithKey (\(_,_,w,b) _ -> w == 8 && b == 8)

gourionColorSubsetBounds :: Int -> M.Map (GourionMaterial,Int) Integer -> (Integer,Integer)
gourionColorSubsetBounds reserved = gourionSubsetBoundsBy
  (\(material,light) mw mb -> gourionColorInventoryWeight reserved light mw mb material)

checkGourionInventoryWeights :: IO ()
checkGourionInventoryWeights = do
  -- Enumerate original inventories and choose squares type by type, without
  -- promotion polynomials or falling-factorial placement weights.
  let inventories rights total =
        [[queen,rooks-rights,bishops,knights,1-fromEnum (rights > 0)]
        | queen <- [0..1], rooks <- [rights..2]
        , bishops <- [0..2], knights <- [0..2]
        , 1+queen+rooks+bishops+knights == total]
      place _ [] = 1
      place free (pieces:rest) = choose free pieces * place (free-pieces) rest
      independent reserved kw kb (i,j,_,_) = sum
        [place (48-reserved-kw-kb-fromEnum (kw > 0)-fromEnum (kb > 0)) (white++black)
        | white <- inventories kw i, black <- inventories kb j]
      cases = [(reserved,kw,kb,(i,j,8,8))
        | reserved <- [0,2], kw <- [0..2], kb <- [0..2], i <- [1..8], j <- [1..8]]
  check "all 1152 original-inventory weights match independent square choices"
    (length cases == 1152 && and
      [gourionInventoryWeight reserved kw kb material == independent reserved kw kb material
      | (reserved,kw,kb,material) <- cases])
  check "original-inventory weights preserve color reversal"
    (and [gourionInventoryWeight reserved kw kb (i,j,8,8)
      == gourionInventoryWeight reserved kb kw (j,i,8,8)
      | (reserved,kw,kb,(i,j,_,_)) <- cases])
  check "reserving the two EP squares cannot increase any inventory weight"
    (and [gourionInventoryWeight 2 kw kb material <= gourionInventoryWeight 0 kw kb material
      | (reserved,kw,kb,material) <- cases, reserved == 0])
  check "castling mask sums agree with independent inventory enumeration"
    (and [gourionSafeSubsetBounds reserved (M.singleton material 1)
      == (independent reserved 0 0 material,
          sum [choose 2 kw * choose 2 kb * independent reserved kw kb material
              | kw <- [0..2], kb <- [0..2]])
      | reserved <- [0,2], material <- [(i,9-i,8,8) | i <- [1..8]]])
  check "original-inventory material weights partition the polynomial"
    (and [sum [gourionInventoryWeight reserved kw kb (i,j,8,8) | i <- [1..8], j <- [1..8]]
      == pawnCountBudgetNonPawnArrangementCount reserved kw kb 8 8
      | reserved <- [0,2], kw <- [0..2], kb <- [0..2]])

checkGourionJointCounter :: IO ()
checkGourionJointCounter = do
  let words4 = [[],[whitePawn],[blackPawn],[whitePawn,blackPawn],[blackPawn,whitePawn]]
      classes4 = S.fromList (map gourionPack (sequence (replicate 4 words4)))
      -- Independent exhaustive injection search, not the Hall-shadow BDD.
      feasible n black squares = assign S.empty
        [[o | o <- [0..n-1], abs (o-f) <= if black then n-3-r else r] | (f,r) <- squares]
      assign _ [] = True
      assign used (options:rest) = or
        [assign (S.insert o used) rest | o <- options, S.notMember o used]
      brute n branch origins classes = sum
        [1 | code <- S.toList classes, let board = gourionUnpack code
        , files <- sequence
            [[(wm,bm,cap) | X.FilePattern wm bm _ _ _ cap <- X.filePatterns n branch f
             , [p | r <- [0..n-3], (p,mask) <- [(whitePawn,wm),(blackPawn,bm)],
                    testBit mask r] == word] | (f,word) <- zip [0..] board]
        , branch == X.Ordinary || or [cap | (_,_,cap) <- files]
        , let squares black = [(f,r) | (f,(wm,bm,_)) <- zip [0..] files,
                          r <- [0..n-3], testBit (if black then bm else wm) r]
        , not origins || (feasible n False (squares False) && feasible n True (squares True))]
      tinyEp = S.fromList $ map gourionPack
        [[[blackPawn],[whitePawn],[],[],[]],
         [[blackPawn],[whitePawn],[blackPawn],[],[]]]
      allEp = S.union tinyEp (S.fromList (map gourionPack
        [[[],[whitePawn],[blackPawn],[],[]],[[],[whitePawn],[],[],[]]]))
      words6 = concat [sequence (replicate n [whitePawn,blackPawn]) | n <- [0..6]]
  check "all 127 file words have unique lossless seven-bit encodings"
    (S.size (S.fromList (map gourionFileCode words6)) == 127
      && all (\file -> gourionUnpack (gourionPack [file]) == [file]) words6)
  check "packed board round trip preserves every tiny class"
    (all (\board -> gourionUnpack (gourionPack board) == board)
      (sequence (replicate 4 words4)))
  mapM_ (\origins -> do
    check "Gourion/Hall product matches exhaustive 4-file injections"
      (gourionJointPawnCount 4 classes4 X.Ordinary origins == brute 4 X.Ordinary origins classes4)
    check "Gourion/Hall product matches exhaustive canonical EP"
      (gourionJointPawnCount 5 tinyEp (X.Target 1) origins == brute 5 (X.Target 1) origins tinyEp)
    check "square-level product agrees with the file-level small-board evaluator"
      (gourionJointPawnCount 4 classes4 X.Ordinary origins
        == gourionJointLanguageReference 4 (gourionLanguage classes4) X.Ordinary origins
       && gourionJointPawnCount 5 tinyEp (X.Target 1) origins
        == gourionJointLanguageReference 5 (gourionLanguage tinyEp) (X.Target 1) origins)
    check "combined EP scan agrees with every separate target and ordinary count"
      (gourionJointTotals 5 (gourionLanguage allEp) origins
        == (gourionJointPawnCount 5 allEp X.Ordinary origins,
            sum [gourionJointPawnCount 5 allEp (X.Target t) origins | t <- [0..4]])))
    [False,True]
  check "EP with two capturers counts a target once, not twice"
    (gourionJointPawnCount 5 tinyEp (X.Target 1) False == 6)
  check "combined EP handles left, right, both, and absent capturers"
    (gourionJointTotals 5 (gourionLanguage allEp) False == (48,7))
  check "empty class language counts zero" (gourionJointPawnCount 8 S.empty X.Ordinary True == 0)

-- Exact four-capture regression values, with color/rank reversal partners.
expectedGourion28 :: M.Map GourionMaterial (Int,Integer,Integer)
expectedGourion28 = M.fromList
  [(key,values)
  | ((i,j,w,b),values) <-
      [((4,8,8,8),(10227,6033146490000,5981030832600))
      ,((5,7,8,8),(52958,18936438288750,18840164080530))
      ,((5,8,7,8),(29462,8674910460000,8612119657980))
      ,((5,8,8,7),(31412,8219341350000,8195310245460))
      ,((6,6,8,8),(86848,26186822538750,26074903765958))
      ,((6,7,7,8),(102002,20439627412500,20361399729060))
      ,((6,7,8,7),(103516,19834169355000,19784665092350))
      ,((6,8,6,8),(31338,4825241887500,4796923741614))
      ,((6,8,7,7),(60822,8445823931250,8425670527032))
      ,((6,8,8,6),(34276,4452756097500,4446588241782))
      ,((7,7,6,8),(66578,7842706841250,7822105375200))
      ,((7,7,7,7),(122524,14128848832500,14106072711590))
      ,((7,8,5,8),(14818,1244649037500,1239079192704))
      ,((7,8,6,7),(39952,3087896377500,3082461476478))
      ,((7,8,7,6),(40810,3018658387500,3015707594214))
      ,((7,8,8,5),(15878,1161422145000,1159582060860))
      ,((8,8,4,8),(2682,128316757500,127916538642))
      ,((8,8,5,7),(9170,420072581250,419597960610))
      ,((8,8,6,6),(13042,589442973750,589063542498))]
  , key <- [(i,j,w,b),(j,i,b,w)]]

checkGourionCaptureClasses :: IO ()
checkGourionCaptureClasses = do
  let root:one:two:_ = gourionCaptureLayers
      counts = map gourionClassPawnCounts gourionCaptureLayers
      flipColors = gourionPack . map (map (\p -> if p == whitePawn then blackPawn else whitePawn) . reverse) . gourionUnpack
      invariant (i,j,w,b) board = w+b-gourionClassOpposed board-(32-i-j-w-b)
      valid captures (i,j,w,b) code = let board = gourionUnpack code in length board == 8 && all ((<=6) . length) board
        && all (`elem` [whitePawn,blackPawn]) (concat board)
        && length (filter (==whitePawn) (concat board)) == w
        && length (filter (==blackPawn) (concat board)) == b
        && i+j+w+b == 32-captures && i >= 1 && j >= 1 && invariant (i,j,w,b) code <= 8
      makeClass white black = gourionPack
        [[color | r <- [0..5], (color,squares) <- [(whitePawn,white),(blackPawn,black)],
             (f,r) `elem` squares] | f <- [0..7]]
      badOriginsWhite = [(0,0),(1,0),(3,0),(4,0),(4,1),(5,0),(6,0),(7,0)]
      badOriginsBlack = [(f,5) | f <- [0,1,2,5,6,7]]
      badCapturesWhite = [(f,1) | f <- [1..7]] ++ [(7,0)]
      badCapturesBlack = [(f,5) | f <- [0..7]]
      originWitness = makeClass badOriginsWhite badOriginsBlack
      captureWitness = makeClass badCapturesWhite badCapturesBlack
  check "Gourion material layers have 1, 4, 10, 20, 35 quadruplets"
    (map M.size gourionCaptureLayers == [1,4,10,20,35])
  check "Gourion published one-capture class counts"
    (M.map S.size root == M.singleton (8,8,8,8) 1
      && M.map S.size one == M.fromList
        [((7,8,8,8),29),((8,7,8,8),29),((8,8,7,8),22),((8,8,8,7),22)])
  check "Gourion recurrence matches the two closed-form small examples"
    (map gourionClassBound (take 2 counts) == map (gourionSmallClassBounds M.!) [32,31])
  check "Gourion capture layers preserve material and opposed-file invariants"
    (and [valid captures material board
      | (captures,layer) <- zip [0..] gourionCaptureLayers
      , (material,classes) <- M.toList layer, board <- S.toList classes])
  check "Gourion individual capture transitions do not increase p-O-c"
    (and [invariant childMaterial child <= invariant material board
      | layer <- init gourionCaptureLayers, (material,classes) <- M.toList layer
      , board <- S.toList classes, (childMaterial,child) <- gourionCaptureChildren material board])
  check "Gourion capture classes preserve file reflection and color-rank symmetry"
    (and [all (\board -> S.member (gourionReflect board) classes
        && S.member (flipColors board) (layer M.! (j,i,b,w))) (S.toList classes)
      | layer <- gourionCaptureLayers, ((i,j,w,b),classes) <- M.toList layer])
  check "Gourion admits a rank assignment that fails pawn origins"
    (S.member originWitness (two M.! (8,8,8,6))
      && not (pawnOriginFeasible False badOriginsWhite)
      && pawnOriginFeasible True badOriginsBlack
      && all (`notElem` badOriginsBlack) badOriginsWhite)
  check "Pawn origins and scalar condition admit a class that fails Gourion"
    (not (S.member captureWitness (two M.! (7,7,8,8)))
      && pawnOriginFeasible False badCapturesWhite && pawnOriginFeasible True badCapturesBlack
      && all (`notElem` badCapturesBlack) badCapturesWhite
      && invariant (7,7,8,8) captureWitness <= 8)
  -- Independently replayed upstream structurepub.m with GNU Octave, at the
  -- source revision cited above. The full sum disagrees with printed Table 4.
  let upstream = M.fromList
        [((6,8,8,8),(350,327229875000)),((7,7,8,8),(777,581662265625))
        ,((7,8,7,8),(526,307364625000)),((7,8,8,7),(546,300439125000))
        ,((8,6,8,8),(350,327229875000)),((8,7,7,8),(546,300439125000))
        ,((8,7,8,7),(526,307364625000)),((8,8,6,8),(198,77843531250))
        ,((8,8,7,7),(378,146870718750)),((8,8,8,6),(198,77843531250))]
  check "30-men classes and pawn counts match the upstream MATLAB replay"
    (M.intersectionWith (,) (M.map S.size two) (counts !! 2) == upstream)
  check "30-men exact capture-class weighted sum"
    (gourionClassBound (counts !! 2) == 229697507894591517525690145200000000)
  check "omitting two same-color-pawn-loss cases reproduces the rounded published row"
    (round (gourionClassBound (M.delete (8,8,6,8) (M.delete (8,8,8,6) (counts !! 2)))
      % 10^(33 :: Int)) == (164 :: Integer))
  let three = gourionCaptureLayers !! 3
      upstream29 = M.fromList
        [((5,8,8,8),(2360,1673024625000)),((8,5,8,8),(2360,1673024625000))
        ,((6,7,8,8),(8604,4154769450000)),((7,6,8,8),(8604,4154769450000))
        ,((6,8,7,8),(5236,2060974125000)),((8,6,8,7),(5236,2060974125000))
        ,((6,8,8,7),(5566,1980617062500)),((8,6,7,8),(5566,1980617062500))
        ,((7,7,7,8),(11618,3539474212500)),((7,7,8,7),(11618,3539474212500))
        ,((7,8,6,8),(3848,884709843750)),((8,7,8,6),(3848,884709843750))
        ,((7,8,7,7),(7484,1604825156250)),((8,7,7,7),(7484,1604825156250))
        ,((7,8,8,6),(4096,844956562500)),((8,7,6,8),(4096,844956562500))
        ,((8,8,5,8),(952,135484650000)),((8,8,8,5),(952,135484650000))
        ,((8,8,6,7),(2584,358203262500)),((8,8,7,6),(2584,358203262500))]
  check "29-men classes and pawn counts match the upstream MATLAB replay"
    (M.intersectionWith (,) (M.map S.size three) (counts !! 3) == upstream29)
  check "29-men exact capture-class weighted sum and published rounding"
    (gourionClassBound (counts !! 3) == 1532751041586344018316202765440000000
      && round (gourionClassBound (counts !! 3) % 10^(34 :: Int)) == (153 :: Integer))
  check "28-men exact class and pawn-count regressions"
    (M.intersectionWith (,) (M.map S.size (gourionCaptureLayers !! 4)) (counts !! 4)
      == M.map (\(classes,pawns,_) -> (classes,pawns)) expectedGourion28)
  check "28-men exact capture-class weighted sum and published rounding"
    (gourionClassBound (counts !! 4) == 5464198544593317198627837646166400000
      && round (gourionClassBound (counts !! 4) % 10^(34 :: Int)) == (546 :: Integer))
  check "material-at-a-time recurrence equals the whole-layer recurrence"
    (and [gourionMaterialClasses parents material == classes
      | (parents,children) <- zip (take 3 gourionCaptureLayers) (drop 1 gourionCaptureLayers)
      , (material,classes) <- M.toList children])

-- Return only evaluated integers; the recognizer and this material's class
-- set can be collected before the next material is built.
data GourionCounts = GourionCounts !Int !Integer !Integer !Integer

runGourion27 :: OpposedFilePawnTable -> OpposedFilePawnTable
  -> IO (M.Map GourionMaterial GourionCounts)
runGourion27 ordinaryOrigins epOrigins = do
  let materials = [(i,j,w,b) | i <- [3..8], j <- [3..8], w <- [3..8], b <- [3..8],
        i+j+w+b == 27]
  check "27-men layer has 56 material cases" (length materials == 56)
  rows <- mapM countMaterial materials
  pure (M.fromList rows)
  where
    countMaterial material@(_,_,w,b) = do
      putStrLn ("Starting Gourion/Hall 27-men material " ++ show material)
      let classes = gourionMaterialClasses (last gourionCaptureLayers) material
          size = S.size classes
          raw = gourionClassPawnCounts (M.singleton material classes) M.! material
          count = gourionJointPawnCount 8 classes
          joint = count X.Ordinary True
          valid code = let board = gourionUnpack code in length board == 8
            && all ((<=6) . length) board
            && length (filter (==whitePawn) (concat board)) == w
            && length (filter (==blackPawn) (concat board)) == b
            && w+b-gourionClassOpposed code-5 <= 8
      check "27-men material, opposed-file and reflection invariants"
        (all (\code -> valid code && S.member (gourionReflect code) classes) (S.toList classes))
      check "27-men recognizer reproduces the closed-form pawn count"
        (count X.Ordinary False == raw)
      check "27-men joint count is strictly refined and contained in both parents"
        (0 < joint && joint < raw && joint <= gourionMaterialPawnCount ordinaryOrigins material)
      ep <- if w == 8 && b == 8 then do
        targets <- mapM (\t -> do
          let ways = count (X.Target t) True
          check "27-men canonical EP containment and reflection"
            (0 <= ways && ways <= count (X.Target t) False
              && ways == count (X.Target (7-t)) True)
          pure ways) [0..3]
        let ways = 2 * sum targets
        check "27-men canonical EP contained in the origin/scalar count"
          (ways <= gourionMaterialPawnCount epOrigins material)
        pure ways
        else pure 0
      let counts = GourionCounts size raw joint ep
      case counts of
        GourionCounts n a h e -> do
          putStrLn ("Completed Gourion/Hall 27-men material " ++ show (material,(n,a,h,e)))
          performGC
          pure (material,counts)

-- This deliberately does not update the accepted full-bound report. Only two
-- sixth-layer materials are evaluated, with at most their four fifth-layer
-- parents retained. Runtime statistics include the forced collection per phase.
runGourion26Pilot :: IO ()
runGourion26Pilot = do
  hSetBuffering stdout LineBuffering
  enabled <- getRTSStatsEnabled
  check "pilot runtime statistics enabled (+RTS -T)" enabled
  checkGourionJointCounter
  check "26-men layer has 84 material cases"
    (length [(i,j,w,b) | i <- [2..8], j <- [2..8], w <- [2..8], b <- [2..8],
      i+j+w+b == 26] == 84)
  check "pilot material recurrence matches complete small layers"
    (and [gourionMaterialClasses parents material == classes
      | (parents,children) <- zip (take 3 gourionCaptureLayers) (drop 1 gourionCaptureLayers)
      , (material,classes) <- M.toList children])
  timed "28-men parents" $ do
    let counts = gourionClassPawnCounts (last gourionCaptureLayers)
    check "pilot 28-men parent classes match the independent replay"
      (M.intersectionWith (,) (M.map S.size (last gourionCaptureLayers)) counts
        == M.map (\(n,raw,_) -> (n,raw)) expectedGourion28)
  timed "28-men joint regressions" $ mapM_ (\(material,classes) ->
    let (_,_,expected) = expectedGourion28 M.! material
    in check "pilot recognizer preserves the 28-men joint regressions"
      (gourionJointPawnCount 8 classes X.Ordinary True == expected))
    (M.toList (last gourionCaptureLayers))
  mapM_ countMaterial [(2,8,8,8),(6,6,7,7)]
  putStrLn "All 26-men pilot checks passed; 2 of 84 materials, not a complete layer."
  where
    -- Exact fifth-layer raw counts independently replayed with Octave. The
    -- pilot checks its selected parents before constructing either child.
    expectedParents = M.fromList
      [((3,8,8,8),(31299,16183108989000,16002005055264))
      ,((7,6,7,7),(808770,58841960827500,58658463659716))
      ,((6,7,7,7),(808770,58841960827500,58658463659716))
      ,((6,6,8,7),(787528,96257446834500,95790676965820))
      ,((6,6,7,8),(787528,96257446834500,95790676965820))]
    timed label action = do
      putStrLn ("Pilot starting " ++ label)
      before <- getRTSStats
      start <- getMonotonicTimeNSec
      result <- action
      performGC
      end <- getMonotonicTimeNSec
      after <- getRTSStats
      putStrLn ("Pilot phase " ++ show label ++ ": (seconds,allocated-bytes,live-bytes,cumulative-max-live-bytes) "
        ++ show (fromIntegral (end-start) / 1.0e9 :: Double,
          allocated_bytes after-allocated_bytes before,
          gcdetails_live_bytes (gc after),max_live_bytes after))
      pure result
    buildClasses material@(i,j,w,b) = do
      let parents = filter (`M.member` expectedParents)
            [(i+1,j,w,b),(i,j+1,w,b),(i,j,w+1,b),(i,j,w,b+1)]
      check "pilot includes every possible predecessor material"
        (length parents == length (filter (\(a,b',c,d) -> maximum [a,b',c,d] <= 8)
          [(i+1,j,w,b),(i,j+1,w,b),(i,j,w+1,b),(i,j,w,b+1)]))
      built <- mapM (\parent -> timed ("27-men parent " ++ show parent) $ do
        let classes = gourionMaterialClasses (last gourionCaptureLayers) parent
            raw = gourionClassPawnCounts (M.singleton parent classes) M.! parent
            (expectedSize,expectedRaw,expectedJoint) = expectedParents M.! parent
        check "pilot 27-men parent classes and raw counts match the independent replay"
          ((S.size classes,raw) == (expectedSize,expectedRaw))
        check "pilot recognizer preserves the selected 27-men joint regressions"
          (gourionJointPawnCount 8 classes X.Ordinary True == expectedJoint)
        pure (parent,classes)) parents
      timed ("26-men classes " ++ show material) $ do
        let classes = gourionMaterialClasses (M.fromList built) material
        size <- evaluate (S.size classes)
        putStrLn ("Pilot class count " ++ show (material,size))
        pure classes
    countMaterial material@(_,_,w,b) = do
      classes <- buildClasses material
      timed ("26-men invariants " ++ show material) $ check "pilot material, opposed-file and reflection invariants"
        (all (\code -> let board = gourionUnpack code in length board == 8
          && all ((<=6) . length) board
          && length (filter (==whitePawn) (concat board)) == w
          && length (filter (==blackPawn) (concat board)) == b
          && w+b-gourionClassOpposed code-6 <= 8
          && S.member (gourionReflect code) classes) (S.toList classes))
      let count = gourionJointPawnCount 8 classes
          raw = gourionClassPawnCounts (M.singleton material classes) M.! material
          expectedRaw = M.fromList
            [((2,8,8,8),(72269,33613990983000))
            ,((6,6,7,7),(4264104,190386491287200))]
      check "pilot 26-men classes and raw counts match the independent Octave replay"
        ((S.size classes,raw) == expectedRaw M.! material)
      timed ("26-men raw recognizer " ++ show material) $ check "pilot recognizer reproduces closed-form pawn count"
        (count X.Ordinary False == raw)
      joint <- timed ("26-men Hall product " ++ show material) $ evaluate (count X.Ordinary True)
      check "pilot joint count strictly refines the raw count" (0 < joint && joint < raw)
      putStrLn ("Pilot ordinary result " ++ show (material,S.size classes,raw,joint))
      if w == 8 && b == 8 then do
        targets <- mapM (\t -> timed ("26-men EP " ++ show (material,t)) $ do
          let ways = count (X.Target t) True
          check "pilot EP containment and reflection"
            (0 <= ways && ways <= count (X.Target t) False
              && ways == count (X.Target (7-t)) True)
          pure ways) [0..3]
        check "pilot endpoint EP count preserves the first pilot result"
          (2*sum targets == 8499476632924)
        putStrLn ("Pilot canonical EP result " ++ show (material,2*sum targets))
        else pure ()

-- The next-layer pilot retains only the ancestors needed by one child. Its
-- report is separate from the accepted full-bound checkpoints.
runGourion25Pilot :: IO ()
runGourion25Pilot = runGourion25Materials "publication/gourion25_pilot.txt"
  [(1,8,8,8),(4,5,8,8)]

-- Separate entrypoints keep each uncomputed material within the pilot budget.
runGourion25Case2, runGourion25Case3, runGourion25Case5,
  runGourion25Case6, runGourion25Case7, runGourion25Case8 :: IO ()
runGourion25Case2 = runGourion25Case 2
runGourion25Case3 = runGourion25Case 3
runGourion25Case5 = runGourion25Case 5
runGourion25Case6 = runGourion25Case 6
runGourion25Case7 = runGourion25Case 7
runGourion25Case8 = runGourion25Case 8

runGourion25Case :: Int -> IO ()
runGourion25Case i = do
  check "25-men remaining case is one of the six uncomputed materials"
    (i `elem` [2,3,5,6,7,8])
  runGourion25Materials ("publication/gourion25_case_" ++ show i ++ ".txt")
    [(i,9-i,8,8)]

gourion25RawRegressions :: M.Map GourionMaterial (Int,Integer)
gourion25RawRegressions = M.fromList
  [(key,counts) | ((i,j,w,b),counts) <-
    [((1,8,8,8),(132671,56140870867200))
    ,((2,7,8,8),(1271643,279229832700660))
    ,((3,6,8,8),(4545322,648177927590415))
    ,((4,5,8,8),(8090584,939219291968445))]
  , key <- [(i,j,w,b),(j,i,b,w)]]

runGourion25Materials :: FilePath -> [GourionMaterial] -> IO ()
runGourion25Materials destination materials = do
  hSetBuffering stdout LineBuffering
  enabled <- getRTSStatsEnabled
  check "25-men pilot runtime statistics enabled (+RTS -T)" enabled
  checkGourionJointCounter
  checkGourionCaptureClasses
  check "25-men sixteen-pawn subset has eight materials"
    (([(i,j,8,8) | i <- [1..8], j <- [1..8], i+j == 9] :: [GourionMaterial])
      == [(i,9-i,8,8) | i <- [1..8]])
  check "25-men requested materials are distinct members of the subset"
    (not (null materials) && S.size (S.fromList materials) == length materials
      && all (`elem` [(i,9-i,8,8) | i <- [1..8]]) materials)
  check "25-men independent regressions cover all eight materials"
    (M.keys gourion25RawRegressions == [(i,9-i,8,8) | i <- [1..8]])
  check "25-men pilot recurrence agrees with complete small layers"
    (and [gourionMaterialClasses parents material == classes
      | (parents,children) <- zip (take 3 gourionCaptureLayers) (drop 1 gourionCaptureLayers)
      , (material,classes) <- M.toList children])
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
      q = keep ordinary
      qep = keep ep
  check "25-men cached Hall tables have nonnegative coefficients"
    (all (>=0) q && all (>=0) qep)
  rows <- mapM (countMaterial q qep) materials
  let report = unlines
        (["25-men sixteen-pawn subset: " ++ show (length materials)
            ++ " of eight materials, not a full bound."
         ,"Columns: material, classes, class-only pawns, joint pawns, canonical EP."]
         ++ [show (material,size,raw,joint,epWays)
            | (material,GourionCounts size raw joint epWays) <- rows])
  putStr report
  writeFile destination report
  putStrLn "All 25-men pilot checks passed; accepted full-bound reports are unchanged."
  where
    expectedParents = M.fromList
      [(key,counts) | ((i,j,w,b),counts) <-
      [((3,8,8,8),(31299,16183108989000,16002005055264))
      ,((4,7,8,8),(209633,61040072076750,60566942214470))
      ,((5,6,8,8),(485460,105155928346500,104470791308606))
      ,((2,8,8,8),(72269,33613990983000,33160353418800))
      ,((3,7,8,8),(590899,147442773676500,145936560122808))
      ,((4,6,8,8),(1750806,299908187624025,297261626599805))
      ,((5,5,8,8),(2460592,371748704398800,368612414377498))]
      , key <- [(i,j,w,b),(j,i,b,w)]]
    timed label action = do
      putStrLn ("25-men pilot starting " ++ label)
      before <- getRTSStats
      start <- getMonotonicTimeNSec
      result <- action
      performGC
      end <- getMonotonicTimeNSec
      after <- getRTSStats
      putStrLn ("25-men pilot phase " ++ show label
        ++ ": (seconds,allocated-bytes,live-bytes,cumulative-max-live-bytes) "
        ++ show (fromIntegral (end-start)/1.0e9 :: Double,
          allocated_bytes after-allocated_bytes before,
          gcdetails_live_bytes (gc after),max_live_bytes after))
      pure result
    buildClasses material@(i,j,w,b)
      | i+j+w+b == 28 = pure (last gourionCaptureLayers M.! material)
      | otherwise = do
          let parents = filter (\(a,b',_,_) -> a <= 8 && b' <= 8)
                [(i+1,j,8,8),(i,j+1,8,8)]
          check "25-men pilot omits no predecessor with surviving pawns"
            (w == 8 && b == 8 && i >= 1 && j >= 1 && not (null parents))
          built <- mapM (\parent -> do
            classes <- buildClasses parent
            pure (parent,classes)) parents
          timed ("classes " ++ show material) $ do
            let classes = gourionMaterialClasses (M.fromList built) material
            size <- evaluate (S.size classes)
            putStrLn ("25-men pilot class count " ++ show (material,size))
            case M.lookup material expectedParents of
              Just (expectedSize,expectedRaw,expectedJoint) -> do
                check "25-men parent classes and raw counts match independent replay"
                  ((size,gourionClassPawnCounts (M.singleton material classes) M.! material)
                    == (expectedSize,expectedRaw))
                check "25-men parent joint count preserves the verified regression"
                  (gourionJointPawnCount 8 classes X.Ordinary True == expectedJoint)
              Nothing -> check "25-men pilot unverified material is a requested child"
                (material `elem` materials)
            pure classes
    countMaterial q qep material = do
      classes <- buildClasses material
      size <- evaluate (S.size classes)
      timed ("invariants " ++ show material) $ check "25-men material, opposed-file and reflection invariants"
        (all (\code -> let board = gourionUnpack code in length board == 8
          && all ((<=6) . length) board
          && length (filter (==whitePawn) (concat board)) == 8
          && length (filter (==blackPawn) (concat board)) == 8
          && gourionClassOpposed code >= 1
          && S.member (gourionReflect code) classes) (S.toList classes))
      -- Force summaries before language compilation; deferred summaries retain classes.
      raw <- evaluate (gourionClassPawnCounts (M.singleton material classes) M.! material)
      check "25-men classes and raw counts match the independent replay"
        ((size,raw) == gourion25RawRegressions M.! material)
      let count = gourionJointPawnCount 8 classes
      timed ("raw recognizer " ++ show material) $ check "25-men recognizer reproduces the closed-form pawn count"
        (count X.Ordinary False == raw)
      joint <- timed ("Hall product " ++ show material) $ evaluate (count X.Ordinary True)
      check "25-men joint count strictly refines and is contained in both parents"
        (0 < joint && joint < raw && joint <= gourionMaterialPawnCount q material)
      putStrLn ("25-men pilot ordinary result " ++ show (material,size,raw,joint))
      targets <- mapM (\t -> timed ("EP " ++ show (material,t)) $ do
        let ways = count (X.Target t) True
        check "25-men canonical EP containment and reflection"
          (0 <= ways && ways <= count (X.Target t) False
            && ways == count (X.Target (7-t)) True)
        pure ways) [0..3]
      let ep = 2*sum targets
      check "25-men canonical EP contained in the origin/scalar count"
        (0 < ep && ep <= gourionMaterialPawnCount qep material)
      let counts = GourionCounts size raw joint ep
      case counts of
        GourionCounts n a h e -> do
          putStrLn ("Completed Gourion/Hall 25-men pilot material " ++ show (material,(n,a,h,e)))
          performGC
          pure (material,counts)

-- Validate every checkpoint before either collecting or weighting the rows.
loadGourion25All16Counts :: OpposedFilePawnTable -> OpposedFilePawnTable
  -> IO (M.Map GourionMaterial (Int,Integer,Integer,Integer))
loadGourion25All16Counts ordinaryOrigins epOrigins = do
  let requests = ("publication/gourion25_pilot.txt",[(1,8,8,8),(4,5,8,8)])
        : [("publication/gourion25_case_" ++ show i ++ ".txt",[(i,9-i,8,8)])
          | i <- [2,3,5,6,7,8]]
  batches <- mapM (\(path,materials) -> do
    contents <- readFile path
    let parse line = case reads line of
          [(row,"")] -> row
          _ -> error ("Invalid completed 25-men row in " ++ path)
        rows = map parse (drop 2 (lines contents))
    check "25-men checkpoint has exactly its requested materials"
      ([material | (material,_,_,_,_) <- rows] == materials)
    pure rows) requests
  let rows = concat batches
      table = M.fromList [(material,(size,raw,joint,ep))
        | (material,size,raw,joint,ep) <- rows]
      materials = [(i,9-i,8,8) | i <- [1..8]]
  check "25-men checkpoints cover all eight materials without duplication"
    (length rows == 8 && M.keys table == materials)
  check "25-men combined class/raw counts match independent replay"
    (M.map (\(size,raw,_,_) -> (size,raw)) table == gourion25RawRegressions)
  check "25-men ordinary counts preserve color/rank reversal"
    (and [(size,raw,joint) == (size',raw',joint')
      | ((i,j,w,b),(size,raw,joint,_)) <- M.toList table
      , let (size',raw',joint',_) = table M.! (j,i,b,w)])
  check "25-men completed pilot values are preserved"
    (table M.! (1,8,8,8) == (132671,56140870867200,55252893280296,13909399619308)
      && table M.! (4,5,8,8) == (8090584,939219291968445,929320110805633,209202352472562))
  check "25-men combined counts refine both class and origin/scalar counts"
    (and [0 < joint && joint < raw && joint <= gourionMaterialPawnCount ordinaryOrigins material
      && 0 < epWays && epWays <= gourionMaterialPawnCount epOrigins material
      | (material,(_,raw,joint,epWays)) <- M.toList table])
  pure table

-- Collect only completed, separately verified cases. This does not update any
-- accepted bound or infer canonical EP counts from color-reversal symmetry.
runGourion25All16Audit :: IO ()
runGourion25All16Audit = do
  hSetBuffering stdout LineBuffering
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
  table <- loadGourion25All16Counts (keep ordinary) (keep ep)
  let report = unlines
        (["All eight 25-men sixteen-pawn materials; not the full 25-men layer or a full bound."
         ,"Columns: material, classes, class-only pawns, joint pawns, canonical EP."]
         ++ [show (material,size,raw,joint,epWays)
            | (material,(size,raw,joint,epWays)) <- M.toList table])
  putStr report
  writeFile "publication/gourion25_all16_counts.txt" report
  putStrLn "All 25-men combined checks passed; accepted full-bound reports are unchanged."

-- Replace a disjoint material subset of the accepted bound, retaining the
-- original inventory weights and all untouched material/promotion branches.
runGourion25SafeAudit :: IO ()
runGourion25SafeAudit = do
  hSetBuffering stdout LineBuffering
  checkGourionInventoryWeights
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
      q = keep ordinary; qep = keep ep
  check "25-men weighting has nonnegative Hall-table coefficients"
    (all (>=0) q && all (>=0) qep)
  rows <- loadGourion25All16Counts q qep
  completed <- readFile "publication/gourion25_all16_counts.txt"
  let parse line = case reads line of
        [(row,"")] -> row
        _ -> error "invalid completed Gourion count row"
      render material (size,raw,joint,epWays) = (material,size,raw,joint,epWays)
  check "25-men combined artifact equals the verified individual checkpoints"
    (map parse (drop 2 (lines completed)) == map (uncurry render) (M.toList rows))
  precedingText <- readFile "publication/gourion26_safe_bounds.txt"
  let precedingRows = map parse (take 7 (drop 3 (lines precedingText)))
      precedingCounts = M.fromList
        [(material,GourionCounts size raw joint epWays)
        | (material,size,raw,joint,epWays) <- precedingRows]
  check "26-men predecessor checkpoint has exactly its seven materials"
    ([material | (material,_,_,_,_) <- precedingRows] == [(i,10-i,8,8) | i <- [2..8]])
  reproduced <- gourion26SafeReport q qep precedingCounts
  check "26-men checkpoint is reproduced byte for byte before extension"
    (unlines reproduced == precedingText)
  let prefix = "Gourion/Hall refined full bound with 26-men sixteen-pawn subset: "
      preceding = case stripPrefix prefix (last reproduced) of
        Just value -> case reads value of
          [(result,"")] -> result
          _ -> error "invalid preceding full-bound tuple"
        Nothing -> error "missing preceding full-bound tuple"
      oldOrdinary = M.mapWithKey (\material _ -> gourionMaterialPawnCount q material) rows
      oldEp = M.mapWithKey (\material _ -> gourionMaterialPawnCount qep material) rows
      newOrdinary = M.map (\(_,_,joint,_) -> joint) rows
      newEp = M.map (\(_,_,_,epWays) -> epWays) rows
      totals pawns targets =
        let (d,c) = gourionSafeSubsetBounds 0 pawns
            (e,ce) = gourionSafeSubsetBounds 2 targets
        in (d,c,e,ce,2*(c+ce))
      components (d,c,e,ce,n) = [d,c,e,ce,n]
      subtractBounds (d,c,e,ce,n) (d',c',e',ce',n') = (d-d',c-c',e-e',ce-ce',n-n')
      oldSubset = totals oldOrdinary oldEp
      newSubset = totals newOrdinary newEp
      delta = subtractBounds oldSubset newSubset
      revised = subtractBounds preceding delta
      rowDelta material@(i,j,w,b) =
        let (dd,dc,de,dce,_) = subtractBounds
              (totals (M.restrictKeys oldOrdinary (S.singleton material))
                (M.restrictKeys oldEp (S.singleton material)))
              (totals (M.restrictKeys newOrdinary (S.singleton material))
                (M.restrictKeys newEp (S.singleton material)))
            mirror = (j,i,b,w)
            (_,otherEp) = gourionSafeSubsetBounds 2
              (M.singleton material (oldEp M.! mirror - newEp M.! mirror))
        -- Black-just-moved EP for this material is the color/rank reversal of
        -- canonical White-just-moved EP for the opposite material, not itself.
        in (dd,dc,de,dce,2*dc+dce+otherEp)
      perMaterial = [(material,rowDelta material) | material <- M.keys rows]
      (diagram,castling,epCount,castlingEp,positions) = revised
  check "25-men replacement is disjoint from the preceding 26-men subset"
    (S.null (M.keysSet rows `S.intersection` M.keysSet precedingCounts)
      && all (\(i,j,w,b) -> i+j+w+b == 25 && w+b == 16) (M.keys rows))
  check "each 25-men material strictly reduces all five weighted components"
    (all (all (>0) . components . snd) perMaterial)
  check "25-men reductions sum across disjoint material branches"
    (foldl' (zipWith (+)) (replicate 5 0) (map (components . snd) perMaterial) == components delta)
  check "25-men per-material enriched reductions preserve color/rank reversal"
    (and [let (_,_,_,_,other) = M.fromList perMaterial M.! (j,i,b,w)
          in reduction == other
      | ((i,j,w,b),(_,_,_,_,reduction)) <- perMaterial])
  check "25-men subtraction leaves a positive full bound with both sides to move"
    (all (>0) [diagram,castling,epCount,castlingEp,positions]
      && positions == 2*(castling+castlingEp)
      && and (zipWith (>) (components preceding) (components revised)))
  let report = unlines $
        ["Additional Gourion/Hall refinement: all eight 25-men sixteen-pawn materials."
        ,"Only this subset is replaced; other 25-men materials and promotion histories are unchanged."
        ,"Columns: material, classes, class-only pawns, joint pawns, canonical EP."]
        ++ map (show . uncurry render) (M.toList rows)
        ++ ["Old origin/scalar counts: material, ordinary pawns, canonical EP."]
        ++ [show (material,oldOrdinary M.! material,oldEp M.! material) | material <- M.keys rows]
        ++ ["Original-inventory weights: material, ordinary, castling, EP-reserved, castling EP-reserved."]
        ++ [let (a,b) = gourionSafeSubsetBounds 0 (M.singleton material 1)
                (x,y) = gourionSafeSubsetBounds 2 (M.singleton material 1)
            in show (material,a,b,x,y) | material <- M.keys rows]
        ++ ["Columns: diagrams, castling diagrams, canonical EP, castling EP, enriched positions."
           ,"Per-material reductions:"]
        ++ map show perMaterial
        ++ ["Old 25-men sixteen-pawn subset: " ++ show oldSubset
           ,"Joint 25-men sixteen-pawn subset: " ++ show newSubset
           ,"Preceding full bound with 26-men sixteen-pawn subset: " ++ show preceding
           ,"Additional 25-men sixteen-pawn reductions: " ++ show delta
           ,"Gourion/Hall refined full bound with 25-26-men sixteen-pawn subsets: " ++ show revised]
  putStr report
  writeFile "publication/gourion25_safe_bounds.txt" report
  putStrLn "All 25-men weighting checks passed; preceding reports are unchanged."

runGourionAll16SafeAudit :: IO ()
runGourionAll16SafeAudit = do
  hSetBuffering stdout LineBuffering
  previousText <- readFile "publication/gourion25_safe_bounds.txt"
  _ <- evaluate (length previousText)
  runGourion25SafeAudit
  reproduced <- readFile "publication/gourion25_safe_bounds.txt"
  check "preceding 25-men weighted report is reproduced unchanged" (reproduced == previousText)
  previousRows <- loadGourionPrevious16
  text <- readFile "publication/gourion_symbolic16_14.txt"
  let parsed = [(m,(size,raw,joint,epWays))
        | line <- drop 2 (lines text), [((m,size,raw,joint,epWays),"")] <- [reads line]]
      allRows = M.fromList parsed
  check "all sixteen-pawn materials occur exactly once in the completed table"
    (length parsed == 64 && length (lines text) == 66
      && M.keys allRows == [(i,j,8,8) | i <- [1..8], j <- [1..8]])
  check "all 36 earlier materials retain their four saved components"
    (M.restrictKeys allRows (M.keysSet previousRows) == previousRows)
  let rows = M.filterWithKey (\(i,j,_,_) _ -> i+j < 9) allRows
  check "new material subset is exactly the 28 remaining pairs"
    (M.size rows == 28 && S.null (M.keysSet rows `S.intersection` M.keysSet previousRows))
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
      q = keep ordinary; qep = keep ep
      oldOrdinary = M.mapWithKey (\material _ -> gourionMaterialPawnCount q material) rows
      oldEp = M.mapWithKey (\material _ -> gourionMaterialPawnCount qep material) rows
      newOrdinary = M.map (\(_,_,joint,_) -> joint) rows
      newEp = M.map (\(_,_,_,ways) -> ways) rows
      totals pawns targets =
        let (d,c) = gourionSafeSubsetBounds 0 pawns
            (e,ce) = gourionSafeSubsetBounds 2 targets
        in (d,c,e,ce,2*(c+ce))
      subtractBounds (d,c,e,ce,n) (d',c',e',ce',n') = (d-d',c-c',e-e',ce-ce',n-n')
      components (d,c,e,ce,n) = [d,c,e,ce,n]
      preceding = case stripPrefix
        "Gourion/Hall refined full bound with 25-26-men sixteen-pawn subsets: " (last (lines previousText)) of
          Just value | [(result,"")] <- reads value -> result
          _ -> error "missing preceding full-bound tuple"
      oldSubset = totals oldOrdinary oldEp
      newSubset = totals newOrdinary newEp
      delta = subtractBounds oldSubset newSubset
      revised = subtractBounds preceding delta
      perMaterial =
        [(material,(dd,dc,de,dce,2*dc+dce+mirrorEp))
        | material@(i,j,w,b) <- M.keys rows
        , let select table = M.restrictKeys table (S.singleton material)
              (dd,dc,de,dce,_) = subtractBounds
                (totals (select oldOrdinary) (select oldEp))
                (totals (select newOrdinary) (select newEp))
              (_,mirrorEp) = gourionSafeSubsetBounds 2
                (M.singleton material (oldEp M.! (j,i,b,w)-newEp M.! (j,i,b,w)))]
      (d,c,e,ce,n) = revised
  check "all remaining material replacements are contained in the preceding bound"
    (and [raw >= joint && joint > 0 && joint <= oldOrdinary M.! material
          && ways > 0 && ways <= oldEp M.! material && ways <= 8*joint
      | (material,(_,raw,joint,ways)) <- M.toList rows])
  check "per-material reductions are nonnegative and sum to the full correction"
    (all (all (>=0) . components . snd) perMaterial
      && foldl' (zipWith (+)) (replicate 5 0) (map (components . snd) perMaterial) == components delta)
  check "enriched corrections respect color/rank reversal"
    (and [let (_,_,_,_,other) = M.fromList perMaterial M.! (j,i,b,w)
          in reduction == other
      | ((i,j,w,b),(_,_,_,_,reduction)) <- perMaterial])
  check "complete sixteen-pawn correction strictly improves all full-bound components"
    (all (>0) (components delta) && all (>0) [d,c,e,ce,n]
      && n == 2*(c+ce) && and (zipWith (>) (components preceding) (components revised)))
  let report = unlines $
        ["Additional Gourion/Hall refinement: all 28 sixteen-pawn materials with 18--24 men."
        ,"Combined with the previous 36 materials, this covers all 64 sixteen-pawn pairs."
        ,"All branches with fewer than sixteen pawns, including promotion histories, remain unchanged."
        ,"Columns: material, classes, class-only pawns, joint pawns, canonical EP."]
        ++ [show (m,size,raw,joint,ways) | (m,(size,raw,joint,ways)) <- M.toList rows]
        ++ ["Columns: diagrams, castling diagrams, canonical EP, castling EP, enriched positions."
           ,"Per-material reductions:"] ++ map show perMaterial
        ++ ["Old 18--24-men sixteen-pawn subset: " ++ show oldSubset
           ,"Joint 18--24-men sixteen-pawn subset: " ++ show newSubset
           ,"Preceding full bound: " ++ show preceding
           ,"Additional 18--24-men sixteen-pawn reductions: " ++ show delta
           ,"Gourion/Hall refined full bound with all sixteen-pawn materials: " ++ show revised]
  putStr report
  writeFile "publication/gourion_all16_safe_bounds.txt" report
  putStrLn "All complete sixteen-pawn weighting checks passed; preceding reports unchanged."

-- All sixteen pawns survive, so every predecessor also has sixteen pawns.
-- Only the two possible non-pawn-loss parents are needed for each child.
runGourion26Safe :: OpposedFilePawnTable -> OpposedFilePawnTable
  -> IO (M.Map GourionMaterial GourionCounts)
runGourion26Safe ordinaryOrigins epOrigins = do
  checkGourionJointCounter
  let materials = [(i,10-i,8,8) | i <- [2..8]]
  check "26-men sixteen-pawn subset has seven materials" (length materials == 7)
  rows <- mapM countMaterial materials
  let counts = M.fromList rows
      ordinary = M.map (\(GourionCounts _ _ n _) -> n) counts
      raw = M.map (\(GourionCounts _ n _ _) -> n) counts
      symmetric table = and
        [M.lookup (j,i,b,w) table == Just ways | ((i,j,w,b),ways) <- M.toList table]
  check "26-men raw and joint counts preserve color/rank reversal"
    (symmetric raw && symmetric ordinary)
  pure counts
  where
    expectedParents = M.fromList
      [((3,8,8,8),(31299,16183108989000,16002005055264))
      ,((4,7,8,8),(209633,61040072076750,60566942214470))
      ,((5,6,8,8),(485460,105155928346500,104470791308606))
      ,((6,5,8,8),(485460,105155928346500,104470791308606))
      ,((7,4,8,8),(209633,61040072076750,60566942214470))
      ,((8,3,8,8),(31299,16183108989000,16002005055264))]
    countMaterial material@(i,j,_,_) = do
      putStrLn ("Starting Gourion/Hall 26-men sixteen-pawn material " ++ show material)
      start <- getMonotonicTimeNSec
      let parents = filter (\(a,b,_,_) -> a <= 8 && b <= 8)
            [(i+1,j,8,8),(i,j+1,8,8)]
      built <- mapM (\parent -> do
        let classes = gourionMaterialClasses (last gourionCaptureLayers) parent
            raw = gourionClassPawnCounts (M.singleton parent classes) M.! parent
            (expectedSize,expectedRaw,expectedJoint) = expectedParents M.! parent
        check "26-men parent classes and raw counts match the independent replay"
          ((S.size classes,raw) == (expectedSize,expectedRaw))
        check "26-men parent joint count preserves the 27-men regression"
          (gourionJointPawnCount 8 classes X.Ordinary True == expectedJoint)
        pure (parent,classes)) parents
      let classes = gourionMaterialClasses (M.fromList built) material
          size = S.size classes
          raw = gourionClassPawnCounts (M.singleton material classes) M.! material
          count = gourionJointPawnCount 8 classes
          joint = count X.Ordinary True
          valid code = let board = gourionUnpack code in length board == 8
            && all ((<=6) . length) board
            && length (filter (==whitePawn) (concat board)) == 8
            && length (filter (==blackPawn) (concat board)) == 8
            && 16-gourionClassOpposed code-6 <= 8
      check "26-men material, opposed-file and reflection invariants"
        (all (\code -> valid code && S.member (gourionReflect code) classes) (S.toList classes))
      check "26-men recognizer reproduces the closed-form pawn count"
        (count X.Ordinary False == raw)
      check "26-men joint count strictly refines and is contained in both parents"
        (0 < joint && joint < raw && joint <= gourionMaterialPawnCount ordinaryOrigins material)
      putStrLn ("26-men ordinary result " ++ show (material,size,raw,joint))
      targets <- mapM (\t -> do
        let ways = count (X.Target t) True
        check "26-men canonical EP containment and reflection"
          (0 <= ways && ways <= count (X.Target t) False
            && ways == count (X.Target (7-t)) True)
        putStrLn ("26-men EP target " ++ show (material,t,ways))
        pure ways) [0..3]
      let ep = 2*sum targets
      check "26-men canonical EP contained in the origin/scalar count"
        (0 < ep && ep <= gourionMaterialPawnCount epOrigins material)
      check "26-men endpoint preserves the completed pilot"
        (material /= (2,8,8,8)
          || (size,raw,joint,ep) == (72269,33613990983000,33160353418800,8499476632924))
      let counts = GourionCounts size raw joint ep
      case counts of
        GourionCounts n a h e -> do
          putStrLn ("Completed Gourion/Hall 26-men sixteen-pawn material " ++ show (material,(n,a,h,e)))
          performGC
          end <- getMonotonicTimeNSec
          putStrLn ("26-men material seconds " ++ show (material,fromIntegral (end-start)/1.0e9 :: Double))
          pure (material,counts)

-- The accepted 27--32-men audit is a separately verified checkpoint. The
-- subset entrypoint reuses its numeric result; the full audit recomputes it.
gourion27FullBound :: (Integer,Integer,Integer,Integer,Integer)
gourion27FullBound =
  (4256224655633724120303667621917277569824607764,
   4270159458723582244283726927496977597691267961,
   30719113560434120807520993396288232161131556,
   30825663776980844751594488072139865093187490,
   8601970245001126178070642831138234925568910902)

gourion26SafeReport :: OpposedFilePawnTable -> OpposedFilePawnTable
  -> M.Map GourionMaterial GourionCounts -> IO [String]
gourion26SafeReport ordinaryOrigins epOrigins rows = do
  check "26-men correction has exactly the seven sixteen-pawn materials"
    (M.keys rows == [(i,10-i,8,8) | i <- [2..8]])
  let ordinary = M.map (\(GourionCounts _ _ n _) -> n) rows
      ep = M.map (\(GourionCounts _ _ _ n) -> n) rows
      oldOrdinary = M.mapWithKey (\material _ -> gourionMaterialPawnCount ordinaryOrigins material) rows
      oldEp = M.mapWithKey (\material _ -> gourionMaterialPawnCount epOrigins material) rows
      (oldD,oldC) = gourionSafeSubsetBounds 0 oldOrdinary
      (newD,newC) = gourionSafeSubsetBounds 0 ordinary
      (oldE,oldCE) = gourionSafeSubsetBounds 2 oldEp
      (newE,newCE) = gourionSafeSubsetBounds 2 ep
      dd = oldD-newD; dc = oldC-newC; de = oldE-newE; dce = oldCE-newCE
      delta = (dd,dc,de,dce,2*(dc+dce))
      (d,c,e,ce,n) = gourion27FullBound
      revised = (d-dd,c-dc,e-de,ce-dce,n-2*(dc+dce))
  check "26-men correction strictly reduces all five components"
    (all (>0) [dd,dc,de,dce] && all (>0) [d-dd,c-dc,e-de,ce-dce])
  check "26-men enriched count has both sides to move"
    (n-2*(dc+dce) == 2*((c-dc)+(ce-dce)))
  check "26-men material weights partition the original inventory polynomial"
    (and [sum [gourionInventoryWeight reserved kw kb (i,j,8,8) | i <- [1..8], j <- [1..8]]
      == pawnCountBudgetNonPawnArrangementCount reserved kw kb 8 8
      | reserved <- [0,2], kw <- [0..2], kb <- [0..2]])
  pure $
    ["Additional Gourion/Hall refinement: all seven 26-men sixteen-pawn materials."
    ,"Not the complete 26-men layer: no other material or promotion history is changed."
    ,"Columns: material, classes, class-only pawns, joint pawns, canonical EP."]
    ++ [show (material,size,raw,joint,epWays)
       | (material,GourionCounts size raw joint epWays) <- M.toList rows]
    ++ ["Old origin/scalar counts: material, ordinary pawns, canonical EP."]
    ++ [show (material,oldOrdinary M.! material,oldEp M.! material) | material <- M.keys rows]
    ++ ["Columns: diagrams, castling diagrams, canonical EP, castling EP, enriched positions."
       ,"Preceding 27-32-men full bound: " ++ show gourion27FullBound
       ,"Additional 26-men sixteen-pawn reductions: " ++ show delta
       ,"Gourion/Hall refined full bound with 26-men sixteen-pawn subset: " ++ show revised]

runGourion26SafeAudit :: IO ()
runGourion26SafeAudit = do
  hSetBuffering stdout LineBuffering
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
      q = keep ordinary
      qep = keep ep
  check "26-men cached Hall tables have nonnegative coefficients"
    (all (>=0) q && all (>=0) qep)
  rows <- runGourion26Safe q qep
  report <- gourion26SafeReport q qep rows
  let output = unlines report
  putStr output
  writeFile "publication/gourion26_safe_bounds.txt" output
  putStrLn "All seven 26-men sixteen-pawn cases and correction checks passed."

checkGourionWeights :: IO ()
checkGourionWeights = do
  let allowed bishops light = bishops /= 2 || light == 1
      onColors light dark white black = sum
        [ choose light lw * choose dark (white-lw)
          * choose (light-lw) lb * choose (dark-white+lw) (black-lb)
        | lw <- [0..white], lb <- [0..black]
        , allowed white lw, allowed black lb]
      armies = [(1+queen+rooks+bishops+knights,bishops,
                  factorial rooks * factorial knights)
        | queen <- [0..1], rooks <- [0..2], bishops <- [0..2], knights <- [0..2]]
      enumerated = M.fromListWith (+)
        [ ((free,i,j), onColors (free `div` 2) (free-free `div` 2) bw bb
            * fallingPower (free-bw-bb) (i+j-bw-bb) `div` (a*b))
        | free <- [48..64], (i,bw,a) <- armies, (j,bb,b) <- armies]
  check "Gourion balanced bishop weights bound all square-color splits"
    (and [let weight = gourionBishopWeight free bw bb
          in onColors light (free-light) bw bb <= weight
             && onColors (free `div` 2) (free-free `div` 2) bw bb == weight
      | free <- [48..64], bw <- [0..2], bb <- [0..2], light <- [0..free]])
  check "Gourion polynomial weights match 54-by-54 inventory enumeration"
    (M.size enumerated == 17*8*8 && enumerated == gourionNonPawnWeights)
  check "Gourion 32-men example rounds to published Table 4 entry"
    (round ((gourionSmallClassBounds M.! 32) % 10^(30 :: Int)) == (493 :: Integer))
  check "Gourion 31-men example rounds to published Table 4 entry"
    (round ((gourionSmallClassBounds M.! 31) % 10^(32 :: Int)) == (171 :: Integer))

runGourionJointAudit :: OpposedFilePawnTable -> OpposedFilePawnTable -> IO [String]
runGourionJointAudit ordinaryOrigins epOrigins = do
  checkGourionJointCounter
  let classes = M.unions gourionCaptureLayers
      counters = M.map (gourionJointPawnCount 8) classes
      previous = M.unions (take 3 gourionCaptureLayers)
      previousOnly table = M.intersection table previous
      previous29Only table = M.intersection table (M.unions (take 4 gourionCaptureLayers))
      menOnly men = M.filterWithKey (\(i,j,w,b) _ -> i+j+w+b == men)
      plain = gourionClassPawnCounts classes
      safe = M.filterWithKey (\(_,_,w,b) _ -> w == 8 && b == 8) classes
      compareColors table = and
        [M.lookup (j,i,b,w) table == Just ways | ((i,j,w,b),ways) <- M.toList table]
      weightedRows table = M.fromListWith (+)
        [(i+j+w+b, ways * (gourionNonPawnWeights M.! (64-w-b,i,j)))
        | ((i,j,w,b),ways) <- M.toList table]
  joint28 <- M.traverseWithKey (\material _ -> do
    let count = counters M.! material
        raw = count X.Ordinary False
        ways = count X.Ordinary True
    check "class recognizer reproduces the closed-form pawn count" (raw == plain M.! material)
    check "joint count is contained in both parent counts"
      (0 <= ways && ways <= raw && ways <= gourionMaterialPawnCount ordinaryOrigins material)
    putStrLn ("Gourion/Hall ordinary " ++ show material ++ ": " ++ show ways)
    pure ways) classes
  let joint = joint28
  check "joint ordinary counts preserve color/rank reversal" (compareColors joint)
  check "joint origin filter removes some Gourion rank assignments" (joint /= plain)
  check "joint ordinary pawn-count regressions"
    (previousOnly joint == M.union (M.fromList
      [((6,8,8,8),326341305000),((8,6,8,8),326341305000)
      ,((7,8,7,8),306964768500),((8,7,8,7),306964768500)
      ,((8,8,6,8),77799102750),((8,8,8,6),77799102750)]) (previousOnly plain))
  check "29-men joint ordinary pawn-count regressions"
    (menOnly 29 joint == M.fromList
      [((5,8,8,8),1663455387600),((8,5,8,8),1663455387600)
      ,((6,7,8,8),4144815886500),((7,6,8,8),4144815886500)
      ,((6,8,7,8),2052210212820),((8,6,8,7),2052210212820)
      ,((6,8,8,7),1977634955700),((8,6,7,8),1977634955700)
      ,((7,7,7,8),3535311399750),((7,7,8,7),3535311399750)
      ,((7,8,6,8),882227189160),((8,7,8,6),882227189160)
      ,((7,8,7,7),1603473488190),((8,7,7,7),1603473488190)
      ,((7,8,8,6),844493708250),((8,7,6,8),844493708250)
      ,((8,8,5,8),135262121670),((8,8,8,5),135262121670)
      ,((8,8,6,7),358051727160),((8,8,7,6),358051727160)])
  check "pawn origins strictly refine each 29-men material case"
    (and [ways < plain M.! material | (material,ways) <- M.toList (menOnly 29 joint)])
  check "28-men joint ordinary pawn-count regressions"
    (menOnly 28 joint == M.map (\(_,_,ways) -> ways) expectedGourion28)
  check "pawn origins strictly refine each 28-men material case"
    (and [ways < plain M.! material | (material,ways) <- M.toList (menOnly 28 joint)])
  epTargets <- M.traverseWithKey (\material _ -> do
    counts <- mapM (\target -> do
      let count = counters M.! material
          ways = count (X.Target target) True
          raw = count (X.Target target) False
      check "joint EP is contained in the class-only EP count" (0 <= ways && ways <= raw)
      pure ways) [0..3]
    let ways = 2 * sum counts
    check "joint EP is contained in the origin/scalar EP count"
      (ways <= gourionMaterialPawnCount epOrigins material)
    putStrLn ("Gourion/Hall EP " ++ show material ++ ": " ++ show ways)
    pure counts) safe
  let epJoint = M.map ((2*) . sum) epTargets
  check "sixteen-pawn joint canonical EP regressions"
    (previousOnly epJoint == M.fromList
      [((6,8,8,8),100860792480),((7,7,8,8),172923174000)
      ,((7,8,8,8),13475868750),((8,6,8,8),91637825580)
      ,((8,7,8,8),12757500000),((8,8,8,8),902137500)])
  check "29-men sixteen-pawn canonical EP regressions"
    (menOnly 29 epJoint == M.fromList
      [((5,8,8,8),483856851660),((6,7,8,8),1163813540574)
      ,((7,6,8,8),1125205015044),((8,5,8,8),420890603040)])
  check "canonical EP file-reflection identity"
    (and [(epTargets M.! material) !! t
        == (counters M.! material) (X.Target (7-t)) True
      | material <- M.keys safe, t <- [0..3]])
  check "28-men sixteen-pawn canonical EP regressions"
    (menOnly 28 epJoint == M.fromList
      [((4,8,8,8),1649016948606),((5,7,8,8),5017391161392)
      ,((6,6,8,8),6750097310940),((7,5,8,8),4696631655432)
      ,((8,4,8,8),1368490696440)])
  rows27 <- runGourion27 ordinaryOrigins epOrigins
  let sizes = M.union (M.map (\(GourionCounts n _ _ _) -> n) rows27) (M.map S.size classes)
      plainAll = M.union (M.map (\(GourionCounts _ n _ _) -> n) rows27) plain
      jointAll = M.union (M.map (\(GourionCounts _ _ n _) -> n) rows27) joint
      epAll = M.union (M.map (\(GourionCounts _ _ _ n) -> n)
        (M.filterWithKey (\(_,_,w,b) _ -> w == 8 && b == 8) rows27)) epJoint
      safeAll = M.filterWithKey (\(_,_,w,b) _ -> w == 8 && b == 8) jointAll
      previous28Only table = M.intersection table classes
  check "27-men raw and joint counts preserve color/rank reversal"
    (compareColors plainAll && compareColors jointAll)
  -- All sixteen original pawns survive in this branch, so historical
  -- promotions are impossible. No other material branch is changed.
  let oldOrdinary = M.mapWithKey (\material _ -> gourionMaterialPawnCount ordinaryOrigins material) safeAll
      oldEp = M.mapWithKey (\material _ -> gourionMaterialPawnCount epOrigins material) safeAll
      (oldD,oldC) = gourionSafeSubsetBounds 0 oldOrdinary
      (newD,newC) = gourionSafeSubsetBounds 0 jointAll
      (oldE,oldCE) = gourionSafeSubsetBounds 2 oldEp
      (newE,newCE) = gourionSafeSubsetBounds 2 epAll
      delta = (oldD-newD,oldC-newC,oldE-newE,oldCE-newCE,2*(oldC-newC+oldCE-newCE))
      refine restrict =
        let (d,c) = gourionSafeSubsetBounds 0 (restrict oldOrdinary)
            (d',c') = gourionSafeSubsetBounds 0 (restrict jointAll)
            (e,ce) = gourionSafeSubsetBounds 2 (restrict oldEp)
            (e',ce') = gourionSafeSubsetBounds 2 (restrict epAll)
        in (expectedHallDiagram-d+d',expectedHallCastlingDiagram-c+c',
            expectedHallEnPassant-e+e',expectedHallCastlingEnPassant-ce+ce',
            expectedHallPosition-2*(c-c'+ce-ce'))
      revised = refine id
      preceding = refine previousOnly
      preceding29 = refine previous29Only
      preceding28 = refine previous28Only
      components (d,c,e,ce,n) = [d,c,e,ce,n]
      before = weightedRows plainAll
      after = weightedRows jointAll
  check "twenty-one sixteen-pawn material branches" (M.size safeAll == 21)
  check "strict safe refinement of the full enriched bound"
    (newD < oldD && newC < oldC && newE <= oldE && newCE <= oldCE)
  check "preceding 30-32-men joint full-bound regressions"
    (preceding == (4256224661962799669970314142736890868141964564,
      4270159465069541076894869383678299775589888281,
      30719114345381466425424967989980029528705956,
      30825664564214783593315599176312193030970530,
      8601970259267511720976369965709223937241717622))
  check "29-32-men joint full-bound regressions"
    (preceding29 == (4256224658283735647985061887836143067797618964,
      4270159461380177953265699884733175399485555641,
      30719113879864514741819445836772389459521956,
      30825664097276927095997256751189631058872130,
      8601970250954909760723394282968730061088855542))
  check "Gourion-matched joint weighted regression"
    (after M.! 28 == 5453888455681637709533992686402232320
      && after M.! 29 == 1530979351080985131459746321060352000
      && after M.! 30 == 229589626184266611636222241392000000
      && all (\men -> after M.! men == before M.! men) [31,32])
  check "material weights agree with the original inventory polynomial"
    (and [sum [gourionInventoryWeight reserved kw kb (i,j,8,8) | i <- [1..8], j <- [1..8]]
      == pawnCountBudgetNonPawnArrangementCount reserved kw kb 8 8
      | reserved <- [0,2], kw <- [0..2], kb <- [0..2]])
  check "29-men capture layer strictly refines every full-bound component"
    (and (zipWith (>) (components preceding) (components preceding29)))
  check "28-men capture layer strictly refines every full-bound component"
    (and (zipWith (>) (components preceding29) (components preceding28)))
  check "27-men capture layer strictly refines every full-bound component"
    (and (zipWith (>) (components preceding28) (components revised)))
  check "28-32-men joint full-bound regressions"
    (preceding28 == (4256224656115479842660225758270066662786399764,
      4270159459206429943110821300460258367401014041,
      30719113617250858755982268512290061718929956,
      30825663833937992641659007096609498118559330,
      8601970246080735871504960615113735731039146742))
  check "27-32-men full-bound checkpoint regression" (revised == gourion27FullBound)
  rows26 <- runGourion26Safe ordinaryOrigins epOrigins
  report26 <- gourion26SafeReport ordinaryOrigins epOrigins rows26
  pure $ ["Gourion capture classes intersected with both pawn-origin conditions (27-32 men)."
         ,"Columns: (non-pawns W,B,pawns W,B), classes, class-only pawns, joint pawns."]
    ++ [show (material,sizes M.! material,plainAll M.! material,ways)
       | (material,ways) <- M.toList jointAll]
    ++ ["Same Gourion non-pawn weights: men, class-only bound, joint bound."]
    ++ [show (men,before M.! men,after M.! men) | men <- [27..32]]
    ++ ["Sixteen-pawn canonical EP: material, old origin/scalar count, joint count."]
    ++ [show (material,oldEp M.! material,ways) | (material,ways) <- M.toList epAll]
    ++ ["Full-bound refinement changes only sixteen-pawn branches with 27-32 men."
       ,"Columns: diagrams, castling diagrams, canonical EP, castling EP, enriched positions."
       ,"Safe branch reductions: " ++ show delta
       ,"Preceding 30-32-men full bound: " ++ show preceding
       ,"Additional 29-men reductions: " ++ show (zipWith (-) (components preceding) (components preceding29))
       ,"Preceding 29-32-men full bound: " ++ show preceding29
       ,"Additional 28-men reductions: " ++ show (zipWith (-) (components preceding29) (components preceding28))
       ,"Preceding 28-32-men full bound: " ++ show preceding28
       ,"Additional 27-men reductions: " ++ show (zipWith (-) (components preceding28) (components revised))
       ,"Gourion/Hall refined full bound: " ++ show revised]
    ++ report26

boundForFixedRooksWithPolicy :: DirectConstraintPolicy -> Int -> MaterialPawnTable -> Int -> Int -> Integer
boundForFixedRooksWithPolicy policy reserved table whiteFixedRooks blackFixedRooks =
  sum
    [ count
        * nonPawnArrangementCountWithPolicy
          policy
          reserved
          whiteFixedRooks
          blackFixedRooks
          whitePromotions
          blackPromotions
          key
    | (key, count) <- M.toList table
    , whitePromotions <- [0 .. 8 - materialWhite key]
    , blackPromotions <- [0 .. 8 - materialBlack key]
    ]

boundForFixedRooks :: Int -> MaterialPawnTable -> Int -> Int -> Integer
boundForFixedRooks = boundForFixedRooksWithPolicy directConstraintPolicy

castlingAnnotatedBoundWithPolicy :: DirectConstraintPolicy -> Int -> MaterialPawnTable -> Integer
castlingAnnotatedBoundWithPolicy policy reserved table =
  sum
    [ fixedRookMultiplier whiteFixedRooks
        * fixedRookMultiplier blackFixedRooks
        * boundForFixedRooksWithPolicy
          policy
          reserved
          table
          whiteFixedRooks
          blackFixedRooks
    | whiteFixedRooks <- [0 .. 2]
    , blackFixedRooks <- [0 .. 2]
    ]

castlingAnnotatedBound :: Int -> MaterialPawnTable -> Integer
castlingAnnotatedBound = castlingAnnotatedBoundWithPolicy directConstraintPolicy

witnessMultiplicityBoundsForFixedRooksWithPolicy :: DirectConstraintPolicy -> Int -> WitnessMaterialPawnTable -> Int -> Int -> (Integer, Integer)
witnessMultiplicityBoundsForFixedRooksWithPolicy policy reserved table whiteFixedRooks blackFixedRooks
  | denominator exactTotal /= 1 = error "witness-audit exact bound is not integral"
  | denominator witnessTotal /= 1 = error "witness-audit multiplicity bound is not integral"
  | otherwise = (numerator exactTotal, numerator witnessTotal)
  where
    (exactTotal, witnessTotal) =
      foldl'
        addCase
        (0, 0)
        [ (key, counts, whitePromotions, blackPromotions)
        | (key, counts) <- M.toList table
        , whitePromotions <- [0 .. 8 - materialWhite key]
        , blackPromotions <- [0 .. 8 - materialBlack key]
        ]
    addCase (exact, witnesses) (key, counts, whitePromotions, blackPromotions) =
      let terms =
            nonPawnArrangementTermsWithPolicy
              policy
              reserved
              whiteFixedRooks
              blackFixedRooks
              whitePromotions
              blackPromotions
              key
          exactIncrement =
            fromIntegral (witnessCount 0 counts) * sum (map snd terms)
          witnessIncrement =
            sum
              [ fromIntegral (witnessCount requiredOpposedFiles counts) * term
              | (requiredOpposedFiles, term) <- terms
              ]
          exact' = exact + exactIncrement
          witnesses' = witnesses + witnessIncrement
       in exact' `seq` witnesses' `seq` (exact', witnesses')

witnessMultiplicityBoundsForFixedRooks :: Int -> WitnessMaterialPawnTable -> Int -> Int -> (Integer, Integer)
witnessMultiplicityBoundsForFixedRooks =
  witnessMultiplicityBoundsForFixedRooksWithPolicy directConstraintPolicy

castlingAnnotatedWitnessMultiplicityBoundsWithPolicy :: DirectConstraintPolicy -> Int -> WitnessMaterialPawnTable -> (Integer, Integer)
castlingAnnotatedWitnessMultiplicityBoundsWithPolicy policy reserved table =
  foldl' addCase (0, 0) cases
  where
    cases =
      [ (whiteFixedRooks, blackFixedRooks)
      | whiteFixedRooks <- [0 .. 2]
      , blackFixedRooks <- [0 .. 2]
      ]
    addCase (exact, witnesses) (whiteFixedRooks, blackFixedRooks) =
      let multiplier =
            fixedRookMultiplier whiteFixedRooks
              * fixedRookMultiplier blackFixedRooks
          (caseExact, caseWitnesses) =
            witnessMultiplicityBoundsForFixedRooksWithPolicy
              policy
              reserved
              table
              whiteFixedRooks
              blackFixedRooks
          exact' = exact + multiplier * caseExact
          witnesses' = witnesses + multiplier * caseWitnesses
       in exact' `seq` witnesses' `seq` (exact', witnesses')

castlingAnnotatedWitnessMultiplicityBounds :: Int -> WitnessMaterialPawnTable -> (Integer, Integer)
castlingAnnotatedWitnessMultiplicityBounds =
  castlingAnnotatedWitnessMultiplicityBoundsWithPolicy directConstraintPolicy

choose :: Int -> Int -> Integer
choose n k
  | k < 0 || k > n = 0
  | otherwise = factorial n `div` (factorial k * factorial (n - k))

trinomial :: Int -> Int -> Int -> Integer
trinomial n first second = choose n first * choose (n - first) second

opposingPlacements :: Int -> Int -> Int -> Integer
opposingPlacements opposedFiles sandwichedSpace files
  | opposedFiles < 0 || opposedFiles > 8 = 0
  | sandwichedSpace < 0 || sandwichedSpace > 32 = 0
  | files < 0 || files > 8 = 0
  | otherwise = opposingPlacementTable ! (opposedFiles, sandwichedSpace, files)

opposingPlacementTable :: Array (Int, Int, Int) Integer
opposingPlacementTable =
  array
    ((0, 0, 0), (8, 32, 8))
    [ ((opposedFiles, sandwichedSpace, files), count opposedFiles sandwichedSpace files)
    | opposedFiles <- [0 .. 8]
    , sandwichedSpace <- [0 .. 32]
    , files <- [0 .. 8]
    ]
  where
    count 0 0 _ = 1
    count 0 _ _ = 0
    count _ _ 0 = 0
    count opposedFiles sandwichedSpace files =
      opposingPlacements opposedFiles sandwichedSpace (files - 1)
        + sum
          [ fromIntegral (5 - separation)
              * opposingPlacements
                (opposedFiles - 1)
                (sandwichedSpace - separation)
                (files - 1)
          | separation <- [0 .. min sandwichedSpace 4]
          ]

trompWitnessPawnCount :: Int -> Int -> Int -> Integer
trompWitnessPawnCount white black requiredOpposedFiles =
  sum
    [ opposingPlacements requiredOpposedFiles sandwichedSpace 8
        * trinomial
          (48 - (2 * requiredOpposedFiles) - sandwichedSpace)
          (white - requiredOpposedFiles)
          (black - requiredOpposedFiles)
    | sandwichedSpace <- [0 .. 4 * requiredOpposedFiles]
    ]

trompEnPassantWitnessPawnCount :: Int -> Int -> Int -> Integer
trompEnPassantWitnessPawnCount white black requiredOpposedFiles
  | white < 1 || black < 1 = 0
  | otherwise = 14 * (neitherFixedOpposed + bothFixedOpposed + whiteFixedOpposed + blackFixedOpposed)
  where
    -- Tromp fixes a black moved pawn and a white capturer; the direct
    -- canonical branch fixes the color-reversed pair.
    whiteUnfixed = black - 1
    blackUnfixed = white - 1
    pawnSeparation whiteFixed blackFixed fixedSeparation =
      let remainingOpposed = requiredOpposedFiles - whiteFixed - blackFixed
       in sum
            [ opposingPlacements remainingOpposed sandwichedSpace 6
                * trinomial
                  ( 44
                      - requiredOpposedFiles
                      - remainingOpposed
                      - fixedSeparation
                      - sandwichedSpace
                  )
                  (whiteUnfixed + blackFixed - requiredOpposedFiles)
                  (blackUnfixed + whiteFixed - requiredOpposedFiles)
            | sandwichedSpace <- [0 .. 4 * remainingOpposed]
            ]
    neitherFixedOpposed = pawnSeparation 0 0 0
    bothFixedOpposed =
      sum
        [ pawnSeparation 1 1 (whiteSeparation + blackSeparation)
        | requiredOpposedFiles > 1
        , whiteSeparation <- [0 .. 2]
        , blackSeparation <- [0 .. 1]
        ]
    whiteFixedOpposed =
      sum
        [ pawnSeparation 1 0 whiteSeparation
        | requiredOpposedFiles > 0
        , whiteSeparation <- [0 .. 2]
        ]
    blackFixedOpposed =
      sum
        [ pawnSeparation 0 1 blackSeparation
        | requiredOpposedFiles > 0
        , blackSeparation <- [0 .. 1]
        ]

witnessCount :: Int -> WitnessCounts -> Integer
witnessCount requiredOpposedFiles (WitnessCounts a0 a1 a2 a3 a4 a5 a6 a7 a8) =
  case requiredOpposedFiles of
    0 -> a0
    1 -> a1
    2 -> a2
    3 -> a3
    4 -> a4
    5 -> a5
    6 -> a6
    7 -> a7
    8 -> a8
    _ -> 0

rawEnPassantPawnStateCount :: Int -> Int -> Integer
rawEnPassantPawnStateCount white black
  | white == 0 || black == 0 = 0
  | otherwise = remainingWhite * (2 * edgeBlack + 6 * interiorBlack)
  where
    edgeBlack = choose 45 black - choose 44 black
    interiorBlack = choose 45 black - choose 43 black
    remainingWhite = choose (45 - black) (white - 1)

check :: String -> Bool -> IO ()
check label condition =
  if condition
    then pure ()
    else error (label ++ " failed")

checkOrdinaryFilePartition :: IO ()
checkOrdinaryFilePartition =
  check "ordinary file options partition ternary assignments" (actual == expected)
  where
    actual =
      M.fromListWith (+)
        [ ((optionWhite option, optionBlack option, optionOpposed option), optionMultiplicity option)
        | option <- ordinaryOptions
        ]
    -- After choosing occupied squares, the sole non-opposed color order is B*W*.
    expected =
      M.filter (> 0) $ M.fromList
        [ ( (white, black, opposed)
          , if opposed
              then choose 6 white * choose (6 - white) black - choose 6 (white + black)
              else choose 6 (white + black)
          )
        | white <- [0 .. 6]
        , black <- [0 .. 6 - white]
        , opposed <- [False, True]
        ]

checkMaterialStatePartition :: IO ()
checkMaterialStatePartition =
  check "promotion classes and castling masks partition small-board states"
    (actual == expected)
  where
    -- Five labeled squares: king home, two rook homes, and two other squares.
    -- The alphabet is empty, king, queen, rook, bishop, knight; no origin labels.
    actual =
      M.fromListWith (+)
        [ ((length rights, promotions), 1 :: Rational)
        | assignment <- sequence (replicate 5 [0 :: Int .. 5])
        , let count piece = length (filter (== piece) assignment)
        , count 1 == 1
        , rights <- [[], [1], [2], [1, 2]]
        , null rights || assignment !! 0 == 1
        , all (\square -> assignment !! square == 3) rights
        , let promotions =
                sum [max 0 (count piece - original) | (piece, original) <- [(2, 1), (3, 2), (4, 2), (5, 2)]]
        ]
    expected =
      M.filter (> 0) $ M.fromList
        [ ( (fixedRooks, promotions)
          , fromIntegral (fixedRookMultiplier fixedRooks)
              * sum
                [ fromIntegral (fallingPower (5 - fixedPieceCount fixedRooks) pieces) * coefficient
                | (pieces, coefficient) <- M.toList (visiblePromotionPolynomial promotions fixedRooks)
                ]
          )
        | fixedRooks <- [0 .. 2]
        , promotions <- [0 .. 8]
        ]

checkEnPassantProjection :: IO ()
checkEnPassantProjection =
  mapM_
    checkPair
    [(white, black) | white <- [0 .. 8], black <- [0 .. 8]]
  where
    projection =
      M.fromListWith
        (+)
        [ ((pawnWhite key, pawnBlack key), count)
        | (key, count) <- M.toList enPassantPawnTable
        ]
    checkPair pair@(white, black) =
      check
        ("en-passant projection " ++ show pair)
        (M.findWithDefault 0 pair projection == rawEnPassantPawnStateCount white black)

checkTrompEnPassantSupportProjection :: PawnTable -> IO ()
checkTrompEnPassantSupportProjection table =
  mapM_
    checkPair
    [(white, black) | white <- [0 .. 8], black <- [0 .. 8]]
  where
    projection =
      M.fromListWith
        (+)
        [ ((pawnWhite key, pawnBlack key), count)
        | (key, count) <- M.toList table
        ]
    checkPair pair@(white, black) =
      check
        ("Tromp-image en-passant projection " ++ show pair)
        (M.findWithDefault 0 pair projection == rawEnPassantPawnStateCount white black)

checkTrompEnPassantCapacityExamples :: IO ()
checkTrompEnPassantCapacityExamples = do
  let unavailable = emptySpecialFileSupport
      ordinaryOnly = SpecialFileSupport False True False
      fixedTarget = SpecialFileSupport False True True
      plainCapturer = SpecialFileSupport True False False
      ordinaryOpposedCapturer = SpecialFileSupport True True False
      fixedOpposedCapturer = SpecialFileSupport True True True
  check
    "en-passant support requires a capturer"
    (trompEnPassantCapacity 1 ordinaryOnly unavailable unavailable == Nothing)
  check
    "selected target opposition must involve the moved pawn"
    (trompEnPassantCapacity 1 ordinaryOnly plainCapturer unavailable == Just 0)
  check
    "selected target fixed opposition remains witnessable"
    (trompEnPassantCapacity 1 fixedTarget plainCapturer unavailable == Just 1)
  check
    "selected capturer-file opposition must involve the capturer"
    ( trompEnPassantCapacity
        2
        fixedTarget
        ordinaryOpposedCapturer
        unavailable
        == Just 1
    )
  check
    "unchosen adjacent capturer branch remains ordinary"
    ( trompEnPassantCapacity
        3
        fixedTarget
        ordinaryOpposedCapturer
        fixedOpposedCapturer
        == Just 3
    )

checkOpposedFileProjection :: String -> OpposedFilePawnTable -> (Int -> Int -> Integer) -> IO ()
checkOpposedFileProjection label table expected =
  mapM_
    checkPair
    [(white, black) | white <- [0 .. 8], black <- [0 .. 8]]
  where
    checkPair pair@(white, black) =
      check
        (label ++ " projection " ++ show pair)
        ( sum
            [ count
            | ((projectedWhite, projectedBlack, _), count) <- M.toList table
            , projectedWhite == white
            , projectedBlack == black
            ]
            == expected white black
        )

checkWitnessProjection :: WitnessPawnTable -> IO ()
checkWitnessProjection table =
  mapM_
    checkCase
    [ (white, black, requiredOpposedFiles)
    | white <- [0 .. 8]
    , black <- [0 .. 8]
    , requiredOpposedFiles <- [0 .. 8]
    ]
  where
    checkCase (white, black, requiredOpposedFiles) =
      check
        ("ordinary witness projection " ++ show (white, black, requiredOpposedFiles))
        ( sum
            [ witnessCount requiredOpposedFiles counts
            | (key, counts) <- M.toList table
            , pawnWhite key == white
            , pawnBlack key == black
            ]
            == trompWitnessPawnCount white black requiredOpposedFiles
        )

checkEnPassantWitnessProjection :: WitnessPawnTable -> IO ()
checkEnPassantWitnessProjection table =
  mapM_
    checkPair
    [(white, black) | white <- [0 .. 8], black <- [0 .. 8]]
  where
    checkPair pair@(white, black) =
      check
        ("en-passant witness degree-zero projection " ++ show pair)
        ( sum
            [ witnessCount 0 counts
            | (key, counts) <- M.toList table
            , pawnWhite key == white
            , pawnBlack key == black
            ]
            == rawEnPassantPawnStateCount white black
        )

checkEnPassantCapturerWitnessProjection :: WitnessPawnTable -> IO ()
checkEnPassantCapturerWitnessProjection table =
  mapM_
    checkCase
    [ (white, black, requiredOpposedFiles)
    | white <- [0 .. 8]
    , black <- [0 .. 8]
    , requiredOpposedFiles <- [0 .. 8]
    ]
  where
    checkCase (white, black, requiredOpposedFiles) =
      let actual =
            sum
              [ witnessCount requiredOpposedFiles counts
              | (key, counts) <- M.toList table
              , pawnWhite key == white
              , pawnBlack key == black
              ]
          expected = trompEnPassantWitnessPawnCount white black requiredOpposedFiles
       in check
            ( "en-passant capturer-witness projection "
                ++ show (white, black, requiredOpposedFiles)
                ++ ": actual="
                ++ show actual
                ++ ", expected="
                ++ show expected
            )
            (actual == expected)

runEnPassantCapturerProjectionAudit :: IO ()
runEnPassantCapturerProjectionAudit =
  checkEnPassantCapturerWitnessProjection (trompEnPassantWitnessPawnTable ())

printWitnessAuditPair :: String -> (Integer, Integer) -> IO ()
printWitnessAuditPair label (exact, witnesses) = do
  putStrLn (label ++ " exact: " ++ show exact)
  putStrLn (label ++ " witness-weighted: " ++ show witnesses)
  putStrLn
    ( label
        ++ " witness inflation: "
        ++ show (fromIntegral witnesses / fromIntegral exact :: Double)
    )

ordinaryWitnessMultiplicityAudit :: IO ((Integer, Integer), (Integer, Integer))
ordinaryWitnessMultiplicityAudit = do
  let pawnTable = stripWitnessPawnTable ()
  checkWitnessProjection pawnTable
  let materialTable = projectWitnessMaterial pawnTable
      raw = witnessMultiplicityBoundsForFixedRooks 0 materialTable 0 0
      castling = castlingAnnotatedWitnessMultiplicityBounds 0 materialTable
  check "witness-audit ordinary exact diagram" (fst raw == expectedDiagram)
  check "witness-audit ordinary exact castling diagram" (fst castling == expectedCastlingDiagram)
  check "witness-audit ordinary witness diagram" (snd raw == expectedWitnessDiagram)
  check
    "witness-audit ordinary witness castling diagram"
    (snd castling == expectedWitnessCastlingDiagram)
  printWitnessAuditPair "ordinary diagram" raw
  printWitnessAuditPair "castling-annotated ordinary diagram" castling
  pure (raw, castling)

enPassantWitnessMultiplicityAudit :: IO ((Integer, Integer), (Integer, Integer))
enPassantWitnessMultiplicityAudit = do
  let pawnTable = enPassantWitnessPawnTable ()
  checkEnPassantWitnessProjection pawnTable
  let materialTable = projectWitnessMaterial pawnTable
      raw = witnessMultiplicityBoundsForFixedRooks 2 materialTable 0 0
      castling = castlingAnnotatedWitnessMultiplicityBounds 2 materialTable
  check "witness-audit exact en-passant state" (fst raw == expectedEnPassant)
  check
    "witness-audit exact castling en-passant state"
    (fst castling == expectedCastlingEnPassant)
  check "witness-audit witness en-passant state" (snd raw == expectedWitnessEnPassant)
  check
    "witness-audit witness castling en-passant state"
    (snd castling == expectedWitnessCastlingEnPassant)
  printWitnessAuditPair "canonical en-passant state" raw
  printWitnessAuditPair "castling-annotated canonical en-passant state" castling
  pure (raw, castling)

runWitnessMultiplicityAudit :: IO ()
runWitnessMultiplicityAudit = do
  (_, ordinaryCastling) <- ordinaryWitnessMultiplicityAudit
  performGC
  (_, enPassantCastling) <- enPassantWitnessMultiplicityAudit
  let exactPosition = 2 * (fst ordinaryCastling + fst enPassantCastling)
      witnessPosition = 2 * (snd ordinaryCastling + snd enPassantCastling)
      trompPosition = trompReportedPositionCount
      directImprovement = trompPosition - exactPosition
      witnessDeduplication = witnessPosition - exactPosition
  check "witness-audit exact enriched position" (exactPosition == expectedPosition)
  check "witness-audit witness enriched position" (witnessPosition == expectedWitnessPosition)
  printWitnessAuditPair "enriched position" (exactPosition, witnessPosition)
  putStrLn
    ( "witness-deduplication share of the Tromp-to-direct improvement: "
        ++ show
          ( fromIntegral witnessDeduplication
              / fromIntegral directImprovement :: Double
          )
    )

constraintAblationPolicies :: [(String, DirectConstraintPolicy)]
constraintAblationPolicies =
  [ ("full direct geometry", directConstraintPolicy)
  , ( "without stacking costs"
    , directConstraintPolicy {useStackingCaptureCosts = False}
    )
  , ( "without missing-file costs"
    , directConstraintPolicy {useMissingFileCaptureCosts = False}
    )
  , ( "without both geometry costs"
    , directConstraintPolicy
        { useStackingCaptureCosts = False
        , useMissingFileCaptureCosts = False
        }
    )
  , ( "without scalar non-opposed-file floor"
    , directConstraintPolicy {useNonOpposedFileCaptureFloor = False}
    )
  ]

evaluateWitnessPolicies :: Int -> WitnessMaterialPawnTable -> [(String, Integer)]
evaluateWitnessPolicies reserved table = reverse (foldl' evaluate [] constraintAblationPolicies)
  where
    evaluate results (label, policy) =
      let value =
            snd
              ( castlingAnnotatedWitnessMultiplicityBoundsWithPolicy
                  policy
                  reserved
                  table
              )
       in value `seq` ((label, value) : results)

auditResult :: String -> [(String, Integer)] -> Integer
auditResult label results =
  case lookup label results of
    Just value -> value
    Nothing -> error ("missing constraint-ablation result: " ++ label)

ordinaryConstraintAblationAudit :: IO [(String, Integer)]
ordinaryConstraintAblationAudit = do
  let pawnTable = stripWitnessPawnTable ()
  checkWitnessProjection pawnTable
  let results = evaluateWitnessPolicies 0 (projectWitnessMaterial pawnTable)
  mapM_ (\(_, value) -> value `seq` pure ()) results
  pure results

enPassantConstraintAblationAudit :: IO [(String, Integer)]
enPassantConstraintAblationAudit = do
  let pawnTable = trompEnPassantWitnessPawnTable ()
  checkEnPassantCapturerWitnessProjection pawnTable
  let results = evaluateWitnessPolicies 2 (projectWitnessMaterial pawnTable)
  mapM_ (\(_, value) -> value `seq` pure ()) results
  pure results

printConstraintAblation :: (String, Integer) -> IO ()
printConstraintAblation (label, value) = putStrLn (label ++ ": " ++ show value)

runConstraintAblationAudit :: IO ()
runConstraintAblationAudit = do
  ordinary <- ordinaryConstraintAblationAudit
  performGC
  enPassant <- enPassantConstraintAblationAudit
  let enriched =
        [ ( label
          , 2 * (ordinaryValue + auditResult label enPassant)
          )
        | (label, ordinaryValue) <- ordinary
        ]
      full = auditResult "full direct geometry" enriched
      noStacking = auditResult "without stacking costs" enriched
      noMissingFiles = auditResult "without missing-file costs" enriched
      noGeometry = auditResult "without both geometry costs" enriched
      noScalarFloor = auditResult "without scalar non-opposed-file floor" enriched
      trompPosition = trompReportedPositionCount
      totalImprovement = trompPosition - expectedPosition
      oppositionWitnessEffect = expectedWitnessPosition - expectedPosition
      enPassantCapturerWitnessEffect = full - expectedWitnessPosition
      directGeometryEffect = trompPosition - full
      stackingOnlyEffect = trompPosition - noMissingFiles
      missingFilesOnlyEffect = trompPosition - noStacking
      geometryOverlap = stackingOnlyEffect + missingFilesOnlyEffect - directGeometryEffect
      share effect = fromIntegral effect / fromIntegral totalImprovement :: Double
  check "scalar non-opposed-file floor is redundant" (noScalarFloor == full)
  check "fully witness-weighted enriched position" (full == expectedFullyWitnessWeightedPosition)
  check "without-stacking enriched position" (noStacking == expectedWithoutStackingPosition)
  check "missing-file costs are redundant with stacking" (noMissingFiles == full)
  check "removing both direct geometry costs recovers Tromp" (noGeometry == trompPosition)
  check "removing stacking costs is monotone" (full <= noStacking && noStacking <= noGeometry)
  check "removing missing-file costs is monotone" (full <= noMissingFiles && noMissingFiles <= noGeometry)
  check
    "constraint attribution partitions the Tromp-to-direct improvement"
    ( oppositionWitnessEffect
        + enPassantCapturerWitnessEffect
        + directGeometryEffect
        == totalImprovement
    )
  putStrLn "Constraint-ablation enriched-position bounds:"
  mapM_ printConstraintAblation enriched
  putStrLn ("opposition-witness quotienting effect: " ++ show oppositionWitnessEffect)
  putStrLn ("en-passant capturer-witness quotienting effect: " ++ show enPassantCapturerWitnessEffect)
  putStrLn ("direct pawn-geometry effect: " ++ show directGeometryEffect)
  putStrLn ("stacking-only effect: " ++ show stackingOnlyEffect)
  putStrLn ("missing-file-only effect: " ++ show missingFilesOnlyEffect)
  putStrLn ("stacking/missing-file overlap: " ++ show geometryOverlap)
  putStrLn ("opposition-witness share: " ++ show (share oppositionWitnessEffect))
  putStrLn ("en-passant capturer-witness share: " ++ show (share enPassantCapturerWitnessEffect))
  putStrLn ("direct pawn-geometry share: " ++ show (share directGeometryEffect))

runTrompQuotientAudit :: IO ()
runTrompQuotientAudit = do
  let ordinaryDirect =
        castlingAnnotatedBoundWithPolicy
          trompConstraintPolicy
          0
          (projectMaterial stripPawnTable)
      enPassantDirect =
        castlingAnnotatedBoundWithPolicy
          trompConstraintPolicy
          2
          (projectMaterial (trompEnPassantSupportPawnTable ()))
      directPosition = 2 * (ordinaryDirect + enPassantDirect)
  directPosition `seq` pure ()
  performGC
  let ordinaryWitnesses =
        snd
          ( castlingAnnotatedWitnessMultiplicityBoundsWithPolicy
              trompConstraintPolicy
              0
              (projectWitnessMaterial (stripWitnessPawnTable ()))
          )
  ordinaryWitnesses `seq` pure ()
  performGC
  let enPassantWitnesses =
        snd
          ( castlingAnnotatedWitnessMultiplicityBoundsWithPolicy
              trompConstraintPolicy
              2
              (projectWitnessMaterial (trompEnPassantWitnessPawnTable ()))
          )
      witnessPosition = 2 * (ordinaryWitnesses + enPassantWitnesses)
  check "Tromp witness reconstruction" (witnessPosition == trompReportedPositionCount)
  check "quotient does not exceed its witness space" (directPosition <= witnessPosition)
  putStrLn ("same-constraint direct quotient: " ++ show directPosition)
  putStrLn ("reconstructed Tromp witness count: " ++ show witnessPosition)

checkPawnOriginConstraintOverlap :: IO ()
checkPawnOriginConstraintOverlap = do
  let homeWhite = [(f,0) | f <- [0..7]]
      homeBlack = [(f,5) | f <- [0..7]]
      crowdedWhite = (0,1) : take 7 homeWhite
      passedWhite = take 7 homeWhite ++ [(7,3)]
      passedBlack = take 7 homeBlack ++ [(7,2)]
      opposed white black =
        length [() | f <- [0..7],
          or [wr < br | (wf,wr) <- white, (bf,br) <- black, wf == f, bf == f]]
      scalar white black blackPieces =
        case minimumRequiredOpposedFiles 8 8 0 0 8 blackPieces 0 0 of
          Just required -> opposed white black >= required
          Nothing -> False
      examples =
        [ ("starting diagram",homeWhite,homeBlack,8,True,True)
        , ("shared rejection",crowdedWhite,homeBlack,8,False,False)
        , ("pawn-origin-only rejection",crowdedWhite,homeBlack,7,True,False)
        , ("scalar-only rejection",passedWhite,passedBlack,8,False,True)
        ]
  mapM_ (\(label,white,black,pieces,expectedScalar,expectedOrigins) -> do
    check (label ++ " square exclusivity")
      (length white == 8 && length black == 8
        && all (`notElem` black) white)
    check (label ++ " scalar predicate")
      (scalar white black pieces == expectedScalar)
    check (label ++ " pawn-origin predicate")
      ((pawnOriginFeasible False white && pawnOriginFeasible True black) == expectedOrigins))
    examples

loadPawnExclusionTables :: IO ([OpposedFilePawnTable],[OpposedFilePawnTable])
loadPawnExclusionTables = do
  let directory = "publication/mcdonagh_exclusion_tables"
      modes = [X.Unrestricted, X.WhiteFailure, X.BlackFailure, X.BothFailures]
  X.writePawnTables directory
  fingerprint <- X.sourceFingerprint
  let load branch ex = do
        record <- read <$> readFile (X.tablePath directory branch ex)
        check "checkpoint source and parameters"
          (X.recordSource record == fingerprint && X.recordBoard record == 8
            && X.recordLimit record == 8 && X.recordBranch record == branch
            && X.recordExclusion record == ex)
        pure (X.recordTable record)
  ordinary <- mapM (load X.Ordinary) modes
  targets <- mapM (\t -> mapM (load (X.Target t)) modes) [0..3]
  -- File reflection preserves the canonical moved-pawn color and all guards.
  pure (ordinary,[M.map (*2) (M.unionsWith (+) [ts !! i | ts <- targets]) | i <- [0..3]])

-- Optional exact Hall refinement; the default baseline and main are unchanged.
runMcDonaghAudit :: IO ()
runMcDonaghAudit = do
  hSetBuffering stdout LineBuffering
  putStrLn "Checking constraint overlap and material weights."
  checkPawnOriginConstraintOverlap
  checkNoPromotionDiagramCounts
  checkGourionWeights
  putStrLn "Checking capture classes through four captures."
  checkGourionCaptureClasses
  putStrLn "Capture-class checks passed; checking stored pawn tables and weights."
  (ordinary,ep) <- loadPawnExclusionTables
  let keep [base,ew,eb,both] = X.subtractExclusions (base,ew,eb,both)
      keep _ = error "exclusion table arity"
      q = keep ordinary
      qep = keep ep
      swap = M.fromList . map (\((w,b,o),v) -> ((b,w,o),v)) . M.toList
      checkTables tables survivors = do
        check "coefficientwise exclusion bounds"
          (all (>=0) survivors && all (\(k,v) -> v <= M.findWithDefault 0 k (head tables))
            (M.toList survivors))
      projection table = M.fromListWith (+) [((w,b),v) | ((w,b,_),v) <- M.toList table]
  checkTables ordinary q
  checkTables ep qep
  check "ordinary color reversal" (ordinary !! 1 == swap (ordinary !! 2))
  check "ordinary pawn projection"
    (projection (head ordinary) == M.fromList
      [((w,b), choose 48 w * choose (48-w) b) | w <- [0..8], b <- [0..8]])
  check "en-passant pawn projection"
    (projection (head ep) == M.fromList
      [((w,b), rawEnPassantPawnStateCount w b) | w <- [1..8], b <- [1..8]])
  let weights reserved table = M.mapWithKey (\(w,b,o) _ ->
        let key = MaterialPawnKey w b 0 0 0 0 o
            singleton = M.singleton key 1
        in (boundForFixedRooksWithPolicy trompConstraintPolicy reserved singleton 0 0,
            castlingAnnotatedBoundWithPolicy trompConstraintPolicy reserved singleton)) table
      weighted ws = M.foldlWithKey' (\(d,c) key v ->
        let (a,b) = ws M.! key in (d+v*a,c+v*b)) (0,0)
      ordinaryWeights = weights 0 (head ordinary)
      epWeights = weights 2 (head ep)
      ordinaryBounds = map (weighted ordinaryWeights) (ordinary ++ [q])
      epBounds = map (weighted epWeights) (ep ++ [qep])
      counts = zipWith (\(d,cd) (e,ce) -> (d,cd,e,ce,2*(cd+ce))) ordinaryBounds epBounds
      (base,white,black,both,result) = case counts of
        [a,b,c,d,e] -> (a,b,c,d,e)
        _ -> error "weighted exclusion arity"
      minusPlus (a,b,c,d,e) (f,g,h,i,j) (k,l,m,n,o) (p,r,s,t,u) =
        (a-f-k+p,b-g-l+r,c-h-m+s,d-i-n+t,e-j-o+u)
  check "subtraction before and after material weighting"
    (result == minusPlus base white black both)
  check "unchanged coverage-safe baseline"
    (base == (expectedSameConstraintDiagram,expectedSameConstraintCastlingDiagram,
      expectedCoverageSafeEnPassant,expectedCoverageSafeCastlingEnPassant,expectedCoverageSafePosition))
  check "Hall-refined bound regression"
    (result == (expectedHallDiagram,expectedHallCastlingDiagram,expectedHallEnPassant,
      expectedHallCastlingEnPassant,expectedHallPosition))
  -- Reweight the same tables in the inventory-only universe. These weights
  -- ignore O but preserve both material inventories, castling, and EP states.
  let inventoryWeights reserved table = M.mapWithKey (\(w,b) _ ->
        sum [fixedRookMultiplier kw * fixedRookMultiplier kb
          * pawnCountBudgetNonPawnArrangementCount reserved kw kb w b
          | kw <- [0..2], kb <- [0..2]]) (projection table)
      inventoryOrdinaryWeights = inventoryWeights 0 (head ordinary)
      inventoryEpWeights = inventoryWeights 2 (head ep)
      weightedInventory ws = M.foldlWithKey'
        (\total (w,b,_) ways -> total + ways * (ws M.! (w,b))) 0
      inventoryCounts = zipWith (\d e -> 2*(d+e))
        (map (weightedInventory inventoryOrdinaryWeights) (ordinary ++ [q]))
        (map (weightedInventory inventoryEpWeights) (ep ++ [qep]))
      (inventory,inventoryWhite,inventoryBlack,inventoryBoth,originsOnly) =
        case inventoryCounts of
          [a,b,c,d,e] -> (a,b,c,d,e)
          _ -> error "inventory overlap table arity"
      scalarCount = expectedCoverageSafePosition
      jointCount = expectedHallPosition
      overlapCells =
        [ ("scalar pass, pawn origins pass",jointCount)
        , ("scalar pass, pawn origins fail",scalarCount-jointCount)
        , ("scalar fail, pawn origins pass",originsOnly-jointCount)
        , ("scalar fail, pawn origins fail",inventory-originsOnly-scalarCount+jointCount)
        ]
  check "inventory universe regression" (inventory == expectedPawnCountBudgetPosition)
  check "inventory Hall subtraction"
    (originsOnly == inventory-inventoryWhite-inventoryBlack+inventoryBoth)
  check "nonnegative disjoint overlap cells" (all ((>=0) . snd) overlapCells)
  check "overlap cells partition inventory universe"
    (sum (map snd overlapCells) == inventory)
  check "scalar weighting is contained in inventory weighting"
    (and [snd value <= inventoryOrdinaryWeights M.! (w,b)
      | ((w,b,_),value) <- M.toList ordinaryWeights]
      && and [snd value <= inventoryEpWeights M.! (w,b)
        | ((w,b,_),value) <- M.toList epWeights])
  let noPromotionByMen = map noPromotionDiagramCounts (ordinary ++ [q])
      noPromotionTotals = map sum noPromotionByMen
  check "no-promotion diagram regressions"
    (head noPromotionTotals == expectedNoPromotionDiagram
      && last noPromotionTotals == expectedNoPromotionOriginDiagram)
  check "no-promotion exclusion subtraction by total men"
    (and [let [a,b,c,d,e] = map (M.findWithDefault 0 men) noPromotionByMen
          in e == a-b-c+d && 0 <= e && e <= a | men <- [2..32]])
  check "no-promotion specialization is contained in promotion-allowing count"
    (head noPromotionTotals <= expectedSameConstraintDiagram
      && last noPromotionTotals <= expectedHallDiagram)
  let gourionWeightedByMen = map gourionWeightedDiagramBounds (ordinary ++ [q])
  check "Gourion-weighted diagram regressions"
    (sum (head gourionWeightedByMen) == expectedGourionWeightedDiagram
      && sum (last gourionWeightedByMen) == expectedGourionWeightedOriginDiagram)
  check "Gourion-weighted exclusion subtraction by total men"
    (and [let [a,b,c,d,e] = map (M.findWithDefault 0 men) gourionWeightedByMen
          in e == a-b-c+d && 0 <= e && e <= a | men <- [24..32]])
  check "Gourion bishop weights do not increase unrestricted-bishop counts"
    (and [M.findWithDefault 0 men weightedCounts <= M.findWithDefault 0 men raw
      | (weightedCounts,raw) <- zip gourionWeightedByMen noPromotionByMen, men <- [24..32]])
  check "Gourion-weighted 32-men baseline matches the single root class"
    (M.lookup 32 (head gourionWeightedByMen) == M.lookup 32 gourionSmallClassBounds)
  let thirtyClasses = gourionCaptureLayers !! 2
      thirtyPawns = gourionClassPawnCounts thirtyClasses
      thirtyRows =
        [(material, S.size (thirtyClasses M.! material), ways,
           ways * weight, baselineWays * weight, originWays * weight)
        | (material@(i,j,w,b),ways) <- M.toList thirtyPawns
        , let weight = gourionNonPawnWeights M.! (64-w-b,i,j)
              baselineWays = gourionMaterialPawnCount (head ordinary) material
              originWays = gourionMaterialPawnCount q material]
  check "Gourion 30-men classes are contained in the scalar pawn relaxation"
    (and [ways <= gourionMaterialPawnCount (head ordinary) material
      | (material,ways) <- M.toList thirtyPawns])
  check "30-men material comparison partitions the existing weighted sums"
    (sum [a | (_,_,_,_,a,_) <- thirtyRows] == head gourionWeightedByMen M.! 30
      && sum [b | (_,_,_,_,_,b) <- thirtyRows] == last gourionWeightedByMen M.! 30)
  jointReport <- runGourionJointAudit q qep
  let report = unlines
        (["McDonagh Hall-shadow refinement; optional stacking constraints disabled."
         ,"Columns: diagrams, castling diagrams, canonical EP, castling EP, enriched positions."]
         ++ zipWith (\label values -> label ++ ": " ++ show values)
          ["baseline","White failure","Black failure","both failures","Hall survivors"] counts
         ++ ["Disjoint scalar/pawn-origin partition of the inventory-only position universe."
           ,"inventory-only positions: " ++ show inventory
           ,"inventory with pawn origins only: " ++ show originsOnly]
         ++ map (\(label,value) -> label ++ ": " ++ show value) overlapCells
         ++ ["No-promotion-covering diagram specialization: rho_W=rho_B=0; no state enrichment."
            ,"Original type limits do not exclude replacement promotions or enforce bishop square colors."]
         ++ zipWith (\label value -> "no-promotion " ++ label ++ ": " ++ show value)
           ["baseline","White failure","Black failure","both failures","pawn-origin survivors"]
           noPromotionTotals
         ++ ["No-promotion counts by total men: men, baseline, pawn-origin survivors."]
         ++ [show (men, M.findWithDefault 0 men (head noPromotionByMen),
              M.findWithDefault 0 men (last noPromotionByMen)) | men <- [2..32]]
         ++ ["Gourion-matched non-pawn weights, 24-32 men; upper estimates, not exact bishop-constrained counts."
            ,"Gourion source: DanielGourion/ChessDiagrams at 9734a7918af8d911661dae6f3ebc737bad55886d."
            ,"Columns: men, baseline, pawn-origin survivors."]
         ++ [show (men, M.findWithDefault 0 men (head gourionWeightedByMen),
              M.findWithDefault 0 men (last gourionWeightedByMen)) | men <- [24..32]]
         ++ ["Gourion-weighted baseline total (24-32 men): " ++ show (sum (head gourionWeightedByMen))
            ,"Gourion-weighted pawn-origin total (24-32 men): " ++ show (sum (last gourionWeightedByMen))
            ,"Gourion small-class examples, evaluated exactly: " ++ show (M.toList gourionSmallClassBounds)
            ,"Gourion 30-men capture-class reproduction (two abstract captures)."
            ,"Columns: (non-pawns W,B,pawns W,B), classes, pawn arrangements, Gourion weight, baseline weight, pawn-origin weight."]
         ++ map show thirtyRows
         ++ ["Gourion 30-men exact evaluation: " ++ show (gourionClassBound thirtyPawns)
            ,"Published Table 4 gives 1.64e35, unlike the upstream code replay."
            ,"Omitting (8,8,6,8) and (8,8,8,6), diagnostic only: "
              ++ show (gourionClassBound (M.delete (8,8,6,8) (M.delete (8,8,8,6) thirtyPawns)))]
         ++ jointReport)
  putStr report
  writeFile "publication/mcdonagh_exclusion_bounds.txt" report

main :: IO ()
main = do
  checkOrdinaryFilePartition
  checkMaterialStatePartition
  check "eight opposed files require no captures" (minimumCapturesForNonOpposedFiles 8 == 0)
  check "seven opposed files require one capture" (minimumCapturesForNonOpposedFiles 7 == 1)
  check "six opposed files require one capture" (minimumCapturesForNonOpposedFiles 6 == 1)
  check "no opposed files require four captures" (minimumCapturesForNonOpposedFiles 0 == 4)
  check
    "eight-capture sixteen-promotion material guard"
    (minimumRequiredOpposedFiles 0 0 8 8 12 12 0 0 == Just 0)
  check
    "insufficient-capture promotion guard"
    (minimumRequiredOpposedFiles 0 0 8 8 13 13 0 0 == Nothing)
  check
    "one-pawn-per-color opposed-file split"
    ( sum
        [ optionMultiplicity option
        | option <- ordinaryOptions
        , optionWhite option == 1
        , optionBlack option == 1
        , optionOpposed option
        ]
        == 15
    )
  checkTrompEnPassantCapacityExamples
  check
    "legal en-passant special-file counterexample loses one Tromp witness"
    ( trompEnPassantCapacity
        7
        (SpecialFileSupport False True False)
        (SpecialFileSupport True False False)
        emptySpecialFileSupport
        == Just 6
    )
  checkEnPassantProjection
  let trompSupportPawnTable = trompEnPassantSupportPawnTable ()
  checkTrompEnPassantSupportProjection trompSupportPawnTable
  let stripOpposedFileTable = projectOpposedFiles stripPawnTable
      enPassantOpposedFileTable = projectOpposedFiles enPassantPawnTable
  checkOpposedFileProjection "ordinary opposed-file" stripOpposedFileTable rawStripPawnCount
  checkOpposedFileProjection "target-first en-passant opposed-file" enPassantOpposedFileTable rawEnPassantPawnStateCount
  check "empty strip has no opposed files" (M.findWithDefault 0 (0, 0, 0) stripOpposedFileTable == 1)
  check "one white pawn has no opposed file" (M.findWithDefault 0 (1, 0, 0) stripOpposedFileTable == 48)
  let pawnCountBudgetDiagram = pawnCountBudgetBoundForFixedRooks 0 rawStripPawnCount 0 0
      pawnCountBudgetEnPassant = pawnCountBudgetBoundForFixedRooks 2 rawEnPassantPawnStateCount 0 0
      pawnCountBudgetCastlingDiagram = castlingAnnotatedPawnCountBudgetBound 0 rawStripPawnCount
      pawnCountBudgetCastlingEnPassant = castlingAnnotatedPawnCountBudgetBound 2 rawEnPassantPawnStateCount
      pawnCountBudgetPosition = 2 * (pawnCountBudgetCastlingDiagram + pawnCountBudgetCastlingEnPassant)
      opposedFileDiagram = opposedFileCaptureBoundForFixedRooks 0 stripOpposedFileTable 0 0
      opposedFileEnPassant = opposedFileCaptureBoundForFixedRooks 2 enPassantOpposedFileTable 0 0
      opposedFileCastlingDiagram = castlingAnnotatedOpposedFileCaptureBound 0 stripOpposedFileTable
      opposedFileCastlingEnPassant = castlingAnnotatedOpposedFileCaptureBound 2 enPassantOpposedFileTable
      opposedFilePosition = 2 * (opposedFileCastlingDiagram + opposedFileCastlingEnPassant)
      stripMaterialTable = projectMaterial stripPawnTable
      enPassantMaterialTable = projectMaterial enPassantPawnTable
      trompSupportMaterialTable = projectMaterial trompSupportPawnTable
      sameConstraintDiagram =
        boundForFixedRooksWithPolicy
          trompConstraintPolicy
          0
          stripMaterialTable
          0
          0
      sameConstraintEnPassant =
        boundForFixedRooksWithPolicy
          trompConstraintPolicy
          2
          trompSupportMaterialTable
          0
          0
      sameConstraintCastlingDiagram =
        castlingAnnotatedBoundWithPolicy
          trompConstraintPolicy
          0
          stripMaterialTable
      sameConstraintCastlingEnPassant =
        castlingAnnotatedBoundWithPolicy
          trompConstraintPolicy
          2
          trompSupportMaterialTable
      sameConstraintPosition =
        2 * (sameConstraintCastlingDiagram + sameConstraintCastlingEnPassant)
      coverageSafeEnPassant =
        boundForFixedRooksWithPolicy
          trompConstraintPolicy
          2
          enPassantMaterialTable
          0
          0
      coverageSafeCastlingEnPassant =
        castlingAnnotatedBoundWithPolicy
          trompConstraintPolicy
          2
          enPassantMaterialTable
      coverageSafePosition =
        2 * (sameConstraintCastlingDiagram + coverageSafeCastlingEnPassant)
      diagram = boundForFixedRooks 0 stripMaterialTable 0 0
      enPassant = boundForFixedRooks 2 enPassantMaterialTable 0 0
      castlingDiagram = castlingAnnotatedBound 0 stripMaterialTable
      castlingEnPassant = castlingAnnotatedBound 2 enPassantMaterialTable
      position = 2 * (castlingDiagram + castlingEnPassant)
  check "pawn-count promotion-budget diagram bound" (pawnCountBudgetDiagram == expectedPawnCountBudgetDiagram)
  check "pawn-count promotion-budget canonical en-passant bound" (pawnCountBudgetEnPassant == expectedPawnCountBudgetEnPassant)
  check "pawn-count promotion-budget castling diagram bound" (pawnCountBudgetCastlingDiagram == expectedPawnCountBudgetCastlingDiagram)
  check "pawn-count promotion-budget castling en-passant bound" (pawnCountBudgetCastlingEnPassant == expectedPawnCountBudgetCastlingEnPassant)
  check "pawn-count promotion-budget enriched position bound" (pawnCountBudgetPosition == expectedPawnCountBudgetPosition)
  check "opposed-file capture-floor diagram bound" (opposedFileDiagram == expectedOpposedFileDiagram)
  check "opposed-file capture-floor canonical en-passant bound" (opposedFileEnPassant == expectedOpposedFileEnPassant)
  check "opposed-file capture-floor castling diagram bound" (opposedFileCastlingDiagram == expectedOpposedFileCastlingDiagram)
  check "opposed-file capture-floor castling en-passant bound" (opposedFileCastlingEnPassant == expectedOpposedFileCastlingEnPassant)
  check "opposed-file capture-floor enriched position bound" (opposedFilePosition == expectedOpposedFilePosition)
  check "diagram bound" (diagram == expectedDiagram)
  check "canonical en-passant bound" (enPassant == expectedEnPassant)
  check "castling-annotated diagram bound" (castlingDiagram == expectedCastlingDiagram)
  check
    "castling-annotated canonical en-passant bound"
    (castlingEnPassant == expectedCastlingEnPassant)
  check "enriched position bound" (position == expectedPosition)
  check
    "same-constraint diagram bound"
    (sameConstraintDiagram == expectedSameConstraintDiagram)
  check
    "same-constraint canonical en-passant bound"
    (sameConstraintEnPassant == expectedSameConstraintEnPassant)
  check
    "same-constraint castling diagram bound"
    (sameConstraintCastlingDiagram == expectedSameConstraintCastlingDiagram)
  check
    "same-constraint castling canonical en-passant bound"
    (sameConstraintCastlingEnPassant == expectedSameConstraintCastlingEnPassant)
  check
    "same-constraint enriched position bound"
    (sameConstraintPosition == expectedSameConstraintPosition)
  check
    "coverage-safe canonical en-passant bound"
    (coverageSafeEnPassant == expectedCoverageSafeEnPassant)
  check
    "coverage-safe castling canonical en-passant bound"
    (coverageSafeCastlingEnPassant == expectedCoverageSafeCastlingEnPassant)
  check
    "coverage-safe enriched position bound"
    (coverageSafePosition == expectedCoverageSafePosition)
  check
    "Tromp-image quotient is strictly smaller than the coverage-safe count"
    (sameConstraintPosition < coverageSafePosition)
  check
    "coverage-safe count improves Chinchalkar's published upper bound"
    (coverageSafePosition < chinchalkarPublishedPositionBoundApprox)
  check
    "coverage-safe count is smaller than Tromp's reported diagnostic count"
    (coverageSafePosition < trompReportedPositionCount)
  check
    "stacking refinement improves the coverage-safe scalar count"
    (position < coverageSafePosition)
  putStrLn "All direct-strip checks passed."
  putStrLn ("same-constraint diagram bound: " ++ show sameConstraintDiagram)
  putStrLn ("same-constraint canonical en-passant state bound: " ++ show sameConstraintEnPassant)
  putStrLn ("same-constraint castling-annotated diagram bound: " ++ show sameConstraintCastlingDiagram)
  putStrLn ("same-constraint castling-annotated canonical en-passant state bound: " ++ show sameConstraintCastlingEnPassant)
  putStrLn ("same-constraint enriched position bound: " ++ show sameConstraintPosition)
  putStrLn ("coverage-safe canonical en-passant state bound: " ++ show coverageSafeEnPassant)
  putStrLn ("coverage-safe castling-annotated canonical en-passant state bound: " ++ show coverageSafeCastlingEnPassant)
  putStrLn ("coverage-safe enriched position bound: " ++ show coverageSafePosition)
  putStrLn
    ( "Chinchalkar published upper bound (approximately): "
        ++ show chinchalkarPublishedPositionBoundApprox
    )
  putStrLn
    ( "coverage-safe / Chinchalkar bound: "
        ++ show
          ( fromIntegral coverageSafePosition
              / fromIntegral chinchalkarPublishedPositionBoundApprox :: Double
          )
    )
  putStrLn
    ( "Tromp reported count (diagnostic, not coverage-safe): "
        ++ show trompReportedPositionCount
    )
  putStrLn ("pawn-count promotion-budget diagram bound: " ++ show pawnCountBudgetDiagram)
  putStrLn ("pawn-count promotion-budget canonical en-passant state bound: " ++ show pawnCountBudgetEnPassant)
  putStrLn ("pawn-count promotion-budget castling-annotated diagram bound: " ++ show pawnCountBudgetCastlingDiagram)
  putStrLn ("pawn-count promotion-budget castling-annotated canonical en-passant state bound: " ++ show pawnCountBudgetCastlingEnPassant)
  putStrLn ("pawn-count promotion-budget enriched position bound: " ++ show pawnCountBudgetPosition)
  putStrLn ("opposed-file capture-floor diagram bound: " ++ show opposedFileDiagram)
  putStrLn ("opposed-file capture-floor canonical en-passant state bound: " ++ show opposedFileEnPassant)
  putStrLn ("opposed-file capture-floor castling-annotated diagram bound: " ++ show opposedFileCastlingDiagram)
  putStrLn ("opposed-file capture-floor castling-annotated canonical en-passant state bound: " ++ show opposedFileCastlingEnPassant)
  putStrLn ("opposed-file capture-floor enriched position bound: " ++ show opposedFilePosition)
  putStrLn ("diagram bound: " ++ show diagram)
  putStrLn ("canonical en-passant state bound: " ++ show enPassant)
  putStrLn ("castling-annotated diagram bound: " ++ show castlingDiagram)
  putStrLn ("castling-annotated canonical en-passant state bound: " ++ show castlingEnPassant)
  putStrLn ("enriched position bound: " ++ show position)
