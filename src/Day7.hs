{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
module Day7 where

import AoCPrelude
import Data.Char (isAlpha)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

import Linear ( V2(..), (*^) )
import Data.Maybe (mapMaybe, fromJust, isJust, isNothing, fromMaybe)
import Debug.Trace (traceShowId, traceShow)
import qualified Data.Set as Set
import Data.Set (Set)
import Control.Monad (join)
import Data.Functor ((<&>))

-- Debug
import Data.Graph.Inductive qualified as FGL
import Data.Graph.Inductive.PatriciaTree (Gr, UGr)
import Data.Graph.Inductive.Dot

import System.Process ( callCommand )
import Data.Graph.Inductive (Node, Edge, LNode, LEdge, UEdge)
import Data.Tuple (swap)


-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
"""

type LocationID = String

data LocationInstr
  = Absolute (V2 Int)
  | Relative (V2 Int) LocationID
  | Between LocationID LocationID
  deriving (Show, Eq, Ord)

locationIDP :: Parser LocationID
locationIDP = some (satisfy isAlpha)

plusMinusInt :: Parser Int
plusMinusInt
  =  tok "+" *> int
 <|> tok "-" *> (negate <$> int)

locationInstrP :: Parser LocationInstr
locationInstrP = choice
  [ Absolute <$ tok "is at" <*> (V2 <$> int <* tok "," <*> int)
  , Relative <$ tok "is"
             <*> (V2 <$> plusMinusInt <* tok "," <*> plusMinusInt)
             <* tok "from" <*> locationIDP
  , Between <$ tok "is between" <*> locationIDP <* tok "and" <*> locationIDP
  ]

inputLineP :: Parser (LocationID, LocationInstr)
inputLineP = (,) <$> locationIDP <*> locationInstrP

inputP :: Parser (Map LocationID LocationInstr)
inputP = Map.fromList <$> everyLine inputLineP


-- >>> parseMaybe inputP egInput
-- Just (fromList [("A",Absolute 10606 13707),("B",Relative 17 (-161) "A"),("C",Relative (-91) 60 "D"),("D",Between "E" "B"),("E",Absolute 10379 13888),("F",Absolute 9960 13817),("G",Relative 0 0 "H"),("SHOVEL",Between "F" "C")])

inputP' :: Parser (Map LocationID [LocationInstr])
inputP'
  = everyLine inputLineP
    |> fmap (   map (\(x,y) -> (x,[y]))
             .> Map.fromListWith (++)
             .> fmap sort) 


------------
-- Task 1 --
------------

-- >>> task1 egInput
-- V2 10185 13797


task1 :: String -> V2 Int
task1 str = eval (parseInput inputP str) "SHOVEL"

eval :: Map LocationID LocationInstr -> LocationID -> V2 Int
eval m = go
  where
    go locID = case m Map.! locID of
      Absolute pos -> pos
      Relative dPos locID' -> go locID' + dPos
      Between locID1 locID2 -> fmap (`div` 2) (go locID1 + go locID2)

runTask1 :: IO (V2 Int)
runTask1 = runDay 7 task1

------------
-- Task 2 --
------------

-- >>> task2 egInput

task2 :: String -> V2 Int
task2 str = eval' (parseInput inputP' str) "X"

runTask2 :: IO (V2 Int)
runTask2 = runDay 7 task2 -- (parseInput inputP' .> reverseMap ) -- .> (Map.!? "X"))

-- >>> egInput |> parseInput inputP |> reverseMap
-- fromList [("A",Relative (V2 (-17) 161) "B"),("D",Relative (V2 91 (-60)) "C"),("H",Relative (V2 0 0) "G")]

getLocationIDs :: LocationInstr -> [LocationID]
getLocationIDs = \case
  Relative _ loc   -> [loc]
  Between loc loc' -> [loc, loc']
  _                -> []

getLocationIDs' :: LocationInstrRev -> [LocationID]
getLocationIDs' = \case
  RelativeRev _ loc   -> [loc]
  BetweenRev loc loc' -> [loc, loc']

locIDs :: Map LocationID [LocationInstr] -> [LocationID]
locIDs
  = fmap (concatMap getLocationIDs)
 .> Map.toList
 .> concatMap (uncurry (:))
--  .> concatMap snd

uniqueLocIDs :: Map LocationID [LocationInstr] -> [LocationID]
uniqueLocIDs = locIDs .> nub

isAbsolute :: LocationInstr -> Bool
isAbsolute (Absolute _) = True
isAbsolute _            = False

data LocationInstrRev
  = RelativeRev (V2 Int) LocationID
  | BetweenRev LocationID LocationID
  deriving (Show, Eq, Ord)

reverseMap :: Map LocationID [LocationInstr] -> Map LocationID [LocationInstrRev]
reverseMap
  = Map.toList
 .> concatMap (\(loc, instrs)
                      -> [(loc', [RelativeRev dXY loc])
                         | Relative dXY loc' <- instrs
                         ] ++
                         concat
                           [ [ (locY, [BetweenRev loc locZ])
                             , (locZ, [BetweenRev loc locY])
                             ]
                           | Between locY locZ <- instrs
                           ]
             )
 .> Map.fromListWith (++)

-- eval' :: Map LocationID [LocationInstr] -> LocationID -> V2 Int
-- eval' m = go Set.empty Set.empty
--   where
--     revM = reverseMap m

--     go :: Set LocationInstr -> Set LocationInstrRev -> LocationID -> V2 Int
--     go seenFwdSet seenBwdSet locID
--       = traceShow seenFwdSet $ traceShow seenBwdSet $ traceShow locID $ case m Map.!? locID of
--              Just instrs | instrs |> filter (`Set.notMember` seenFwdSet) |> notNull
--                -> instrs
--                   |> traceShow ("fwd: " ++ locID)
--                   |> filter (`Set.notMember` seenFwdSet)
--                   |> traceShowId
--                   |> map (\instr ->
--                              let seenFwdSet' = Set.insert instr seenFwdSet
--                              in case instr of
--                                   Absolute pos -> Just pos
--                                   Relative dPos locID' -> Just (go seenFwdSet' seenBwdSet locID' + dPos)
--                                   Between locID1 locID2
--                                     -> Just (fmap (`div` 2)
--                                                   (go seenFwdSet' seenBwdSet locID1 + go seenFwdSet' seenBwdSet locID2)))
--                   |> traceShowId
--                   |> choice
--                   |> fromJust

--              _ -> traceShow ("try bwd: " ++ locID) $ case revM Map.!? locID of
--                Just instrs
--                  -> instrs
--                     |> traceShow ("bwd: " ++ locID)
--                     |> filter (`Set.notMember` seenBwdSet)
--                     |> traceShowId
--                     |> map (\instrRev ->
--                                let seenBwdSet' = Set.insert instrRev seenBwdSet
--                                in case instrRev of
--                                     RelativeRev dPos locID' -> Just (go seenFwdSet seenBwdSet' locID' + negate dPos)
--                                     BetweenRev locID1 locID2
--                                       -> Just (2 *^ go seenFwdSet seenBwdSet' locID1 - go seenFwdSet seenBwdSet' locID2))
--                     |> traceShowId
--                     |> choice
--                     |> fromJust
--                _ -> error ("locID: " ++ locID)

-- data Loc = Unknown | Loc (V2 Int)
--   deriving (Show, Eq, Ord)

-- fromLocUnsafe :: Loc -> V2 Int
-- fromLocUnsafe (Loc loc) = loc


-- >>> eval' (parseInput inputP' egInput) "SHOVEL"
-- V2 10185 13797


eval' :: Map LocationID [LocationInstr] -> LocationID -> V2 Int
eval' mInit targetLocId
  = converge (stepLocMap .> (\lm -> traceShow (unknownLocs lm) lm)) (Map.fromList (map (, Nothing) allLocationIDs))
    |> traceShowId
    |> (Map.! targetLocId)
    |> fromJust
  where
    m = removeDeadEnds targetLocId mInit
    revM = reverseMap m

    allLocationIDs = nub $ concat
      [ Map.keys m
      , Map.elems m
          |> concatMap (concatMap getLocationIDs)
      ]

    stepLocMap :: Map LocationID (Maybe (V2 Int)) -> Map LocationID (Maybe (V2 Int))
    stepLocMap locMap
      = locMap
        |> Map.mapWithKey (\locId maybeLoc -> case maybeLoc of
             Just l  -> Just l
             Nothing -> choice
                          [ findLocFwd locId
                          , findLocBwd locId
                          ]
           )
        |> sameBetweenEq

      where
        findLocFwd :: LocationID -> Maybe (V2 Int)
        findLocFwd locId = do
          instrs <- m Map.!? locId
          instrs
            |> map (\case Absolute pos -> Just pos
                          Relative dPos yID -> do
                            y <- join $ locMap Map.!? yID
                            Just (y + dPos)
                          Between xID yID -> do
                            x <- join $ locMap Map.!? xID
                            y <- join $ locMap Map.!? yID
                            Just ((x + y) <&> (`div` 2)) -- <&> is <$> backwards, function on the right
                                                         -- (<&>) :: Functor f => f a -> (a -> b) -> f b
                   )
            |> choice

        findLocBwd :: LocationID -> Maybe (V2 Int)
        findLocBwd locId = do
          instrs <- revM Map.!? locId
          instrs
            |> map (\case RelativeRev dPos yID -> do
                            y <- join $ locMap Map.!? yID
                            Just (y + negate dPos)
                          BetweenRev xID yID -> do
                            x <- join $ locMap Map.!? xID
                            y <- join $ locMap Map.!? yID
                            Just ((2 *^ x) - y)
                   )
            |> choice

    sameBetweenEq :: Map LocationID (Maybe (V2 Int)) -> Map LocationID (Maybe (V2 Int))
    sameBetweenEq locMapInit
      = m
        |> Map.toList
        |> concatMap (\(locID', xs) -> map (locID',) xs)
        |> foldl' f locMapInit
      where
        f :: Map LocationID (Maybe (V2 Int)) -> (LocationID, LocationInstr) -> Map LocationID (Maybe (V2 Int))
        f locMap (locId, Between xID yID) = do
          m |> Map.toList
            |> concatMap (\(locID', xs) -> map (locID',) xs)
            |> mapMaybe (\z -> case z of
                                  (locID', Between xID' yID')
                                    |    xID == xID' && yID == yID'
                                      || xID == yID' && yID == xID' -> Just (locId, locID')
                                    | locId == locID' && xID == xID' -> Just (yID, yID')
                                    | locId == locID' && xID == yID' -> Just (yID, xID')
                                    | locId == locID' && yID == yID' -> Just (xID, xID')
                                    | locId == locID' && yID == xID' -> Just (xID, yID')
                                  _ -> Nothing
                        )
            |> foldl' bar locMap
        f locMap _ = locMap

        bar :: Map LocationID (Maybe (V2 Int)) -> (LocationID, LocationID) -> Map LocationID (Maybe (V2 Int))
        bar acc (loc1, loc2)
          = choice
              [ do
                  xy <- join $ acc Map.!? loc1
                  Just (Map.insertWith (<|>) loc2 (Just xy) acc)
              , do
                  xy <- join $ acc Map.!? loc2
                  Just (Map.insertWith (<|>) loc1 (Just xy) acc)
              ]
            |> fromMaybe acc

        -- sameBetweenEq :: LocationID -> Maybe (V2 Int)
        -- sameBetweenEq locId = do
        --   instrs <- m Map.!? locId
        --   instrs
        --     |> map (\case Between xID yID -> do
        --                     m |> Map.filter (any (\i -> i == Between xID yID
        --                                              || i == Between yID xID))
        --                       |> Map.keys
        --                       |> map (\locID' -> join $ locMap Map.!? locID')
        --                       |> choice
        --                   _ -> Nothing
        --            )
        --     |> choice


knownLocs :: Map LocationID (Maybe (V2 Int)) -> Int
knownLocs = Map.elems .> filter isJust .> length

unknownLocs :: Map LocationID (Maybe (V2 Int)) -> Int
unknownLocs = Map.elems .> filter isNothing .> length

sameBetweens :: [LocationInstr] -> _ -- Int
sameBetweens
  = mapMaybe (\case Between x y -> Just (sort [x,y]); _ -> Nothing)
 .> map (,1)
 .> Map.fromListWith (+)
 .> Map.filter (>= 2)



-- >>> runDay 7 (parseInput inputP .> Map.elems .> sameBetweens)
-- fromList [(["BWVDJN","SRM"],2),(["CCP","KWVG"],2),(["CTNSRS","NB"],2),(["FVF","JDVM"],2),(["HJSF","PCWB"],2),(["HRMR","WFFC"],2),(["JDD","PG"],2),(["KMMKK","RGDKN"],2),(["KWKR","NJ"],2),(["PPKB","RP"],2),(["PVDC","VGH"],2),(["QCB","VBJDPQ"],2),(["RQHJ","TJVDBV"],2)]

-- A dead end is a location which occurs only once, without an absolute location.
-- It therefore gives us no useful information and for working out other locations.
isDeadEnd :: LocationID -> Map LocationID [LocationInstr] -> Bool
isDeadEnd locID m = singleOccurence -- && not hasAbsolute
  where
    singleOccurence
      = m
        -- |> fmap (concatMap getLocationIDs)
        |> Map.toList
        |> concatMap (\(locID', instrs) -> map (locID',) instrs)
        |> concatMap (\(locID', instr) -> locID' : getLocationIDs instr)
        |> filter (== locID)
        |> length
        |> (<= 1)

    hasAbsolute
      = m Map.!? locID
        |> fmap (any isAbsolute)
        |> fromMaybe False


notDeadEnd :: LocationID -> Map LocationID [LocationInstr] -> Bool
notDeadEnd locID = not . isDeadEnd locID

-- >>> runDay 7 (parseInput inputP' .> (\m -> locIDs m))

-- >>> runDay 7 (parseInput inputP' .> removeDeadEndsStep "X" .> (\m -> uniqueLocIDs m |> filter (`isDeadEnd` m)))

-- >>> runDay 7 (parseInput inputP' .> converge (removeDeadEndsStep "X"))


-- >>> runDay 7 (parseInput inputP' .> converge (removeDeadEndsStep "X") .> (\m -> uniqueLocIDs m |> filter (`isDeadEnd` m)))
-- ["X"]

-- >>> runDay 7 (parseInput inputP')

removeDeadEnds :: LocationID -> Map LocationID [LocationInstr] -> Map LocationID [LocationInstr]
removeDeadEnds targetLocID = converge (removeDeadEndsStep targetLocID)

removeDeadEndsStep :: LocationID -> Map LocationID [LocationInstr] -> Map LocationID [LocationInstr]
removeDeadEndsStep targetLocId m
  = m
    |> fmap (filter (  getLocationIDs
                    .> all (\locID -> locID == targetLocId || locID `notDeadEnd` m)
                    ))
    |> Map.filterWithKey (\locID instrs -> locID == targetLocId
                                        || notDeadEnd locID m && not (null instrs))

egLocMap :: Map String (Maybe (V2 Int))
egLocMap = Map.fromList [("B",Nothing),("BB",Nothing),("BBK",Nothing),("BCCNF",Nothing),("BCH",Nothing),("BDBJDV",Nothing),("BF",Nothing),("BFCQ",Nothing),("BGBVGF",Nothing),("BGJ",Nothing),("BH",Just (V2 13207 14452)),("BHCHWT",Nothing),("BHMCJ",Nothing),("BHMD",Just (V2 12581 14660)),("BHS",Nothing),("BJ",Nothing),("BJDG",Nothing),("BK",Just (V2 12150 13701)),("BKDD",Nothing),("BKHP",Nothing),("BKP",Just (V2 12327 13380)),("BKQCR",Nothing),("BM",Just (V2 12374 14378)),("BMP",Nothing),("BMS",Nothing),("BMTSVV",Nothing),("BNDGW",Nothing),("BNNCFS",Nothing),("BP",Nothing),("BPQKFV",Just (V2 13060 15527)),("BPRRHF",Nothing),("BQC",Nothing),("BQF",Nothing),("BQJQJQ",Nothing),("BQNDM",Just (V2 12129 14859)),("BQQN",Nothing),("BRJBP",Nothing),("BSBB",Just (V2 13422 13402)),("BSRMWW",Nothing),("BTFRPV",Nothing),("BVBNN",Nothing),("BVFQR",Just (V2 13067 13168)),("BVKN",Nothing),("BVNJCT",Nothing),("BWBV",Nothing),("BWJK",Nothing),("BWJSCN",Nothing),("BWVDJN",Nothing),("C",Nothing),("CBKM",Nothing),("CBKVMD",Nothing),("CCJW",Nothing),("CCP",Nothing),("CDNF",Just (V2 12498 14036)),("CGJPMR",Nothing),("CH",Just (V2 12901 13385)),("CHBWTC",Nothing),("CJW",Nothing),("CK",Just (V2 12748 15591)),("CKBQ",Nothing),("CKMP",Nothing),("CKNS",Nothing),("CM",Nothing),("CMF",Just (V2 12998 13790)),("CMJ",Nothing),("CNBP",Nothing),("CP",Nothing),("CPT",Just (V2 12318 13439)),("CQRMT",Just (V2 12082 13966)),("CRFD",Nothing),("CSFVVF",Nothing),("CSW",Nothing),("CTFF",Nothing),("CTNSRS",Nothing),("CV",Nothing),("CVRD",Nothing),("CVTNMH",Nothing),("CVWVG",Nothing),("CWDHBG",Just (V2 12952 13205)),("CWDQ",Nothing),("CWFBW",Nothing),("CWQQS",Nothing),("CWSMJ",Nothing),("D",Just (V2 12735 13741)),("DBHF",Nothing),("DBHJ",Nothing),("DBSJ",Nothing),("DBSQJK",Just (V2 13648 12608)),("DC",Nothing),("DCF",Nothing),("DCJR",Nothing),("DD",Just (V2 13366 13401)),("DDDWB",Just (V2 13103 14401)),("DFJ",Nothing),("DFN",Nothing),("DGBH",Nothing),("DHHVFG",Nothing),("DHT",Nothing),("DJBHC",Nothing),("DKSKJ",Nothing),("DKWG",Nothing),("DKWWS",Nothing),("DM",Nothing),("DN",Nothing),("DNFJRN",Nothing),("DNTNJ",Nothing),("DP",Just (V2 12588 13365)),("DPJPPV",Nothing),("DPKQGF",Just (V2 13297 12806)),("DPPJJ",Nothing),("DQM",Just (V2 13169 13882)),("DRCBN",Nothing),("DS",Nothing),("DSQ",Nothing),("DSQMQ",Nothing),("DT",Just (V2 12768 14810)),("DTC",Nothing),("DTG",Nothing),("DTHKT",Just (V2 13194 13868)),("DV",Nothing),("DVDS",Nothing),("DW",Just (V2 13340 13260)),("DWFCWH",Nothing),("DWTR",Nothing),("FBFBBF",Nothing),("FC",Nothing),("FCFQD",Nothing),("FD",Nothing),("FFB",Nothing),("FFNN",Nothing),("FGKR",Nothing),("FGMHM",Nothing),("FGS",Nothing),("FGTJW",Nothing),("FHMJFS",Nothing),("FHNC",Nothing),("FJD",Nothing),("FJM",Nothing),("FK",Nothing),("FKBR",Nothing),("FKFQ",Just (V2 11513 13693)),("FKKJ",Nothing),("FKNB",Nothing),("FKTCGJ",Just (V2 12999 13939)),("FMN",Just (V2 12761 13783)),("FMS",Just (V2 12531 13903)),("FMWMDG",Nothing),("FN",Nothing),("FNBR",Nothing),("FNK",Nothing),("FNTN",Nothing),("FQBMJ",Just (V2 12683 14001)),("FQVS",Nothing),("FQW",Nothing),("FR",Nothing),("FRJNGH",Just (V2 12999 14603)),("FS",Nothing),("FSGWDR",Nothing),("FSSGVV",Nothing),("FT",Nothing),("FTKPRM",Nothing),("FVF",Nothing),("FVQHP",Just (V2 12917 15714)),("FWCH",Nothing),("FWFJ",Nothing),("FWHQW",Nothing),("FWP",Nothing),("G",Nothing),("GB",Nothing),("GBPB",Nothing),("GC",Nothing),("GCQGTT",Nothing),("GCRHQW",Nothing),("GCSPJC",Nothing),("GDJ",Just (V2 11868 14414)),("GDJSJG",Nothing),("GDKHV",Nothing),("GDNVMG",Just (V2 12451 14227)),("GGDHS",Nothing),("GHB",Nothing),("GHHWC",Nothing),("GHKNR",Nothing),("GJBHTW",Nothing),("GJSRG",Nothing),("GK",Nothing),("GKGJQG",Nothing),("GKKDG",Nothing),("GMGBK",Nothing),("GMHKCC",Just (V2 12587 14318)),("GMV",Nothing),("GN",Nothing),("GNTSDT",Just (V2 12681 13450)),("GPBWF",Nothing),("GPPQ",Nothing),("GPTBSK",Nothing),("GPV",Nothing),("GR",Nothing),("GRPKCF",Nothing),("GS",Nothing),("GSBP",Nothing),("GSTW",Nothing),("GSVWF",Nothing),("GT",Nothing),("GTKS",Nothing),("GTTF",Nothing),("GVBRKG",Nothing),("GVQMV",Just (V2 12171 13551)),("GWKWP",Nothing),("GWMWFT",Nothing),("HC",Nothing),("HCHJG",Nothing),("HCSG",Nothing),("HCWQ",Just (V2 12509 13420)),("HD",Nothing),("HDKDM",Nothing),("HDVFMD",Nothing),("HDWW",Nothing),("HFDR",Nothing),("HFM",Nothing),("HFN",Nothing),("HFQ",Nothing),("HFWQVC",Nothing),("HGJBWD",Nothing),("HGNJV",Just (V2 12748 15591)),("HH",Nothing),("HHNP",Nothing),("HJSF",Nothing),("HMF",Just (V2 12804 14010)),("HMRWS",Nothing),("HNNBK",Nothing),("HNVWGS",Nothing),("HPDB",Nothing),("HPQNV",Just (V2 13274 13160)),("HQWGMM",Nothing),("HRCD",Just (V2 12355 13664)),("HRMR",Nothing),("HS",Just (V2 13691 12650)),("HTF",Nothing),("HTWGW",Nothing),("HVC",Nothing),("JCSWFM",Just (V2 13032 13938)),("JCT",Nothing),("JCV",Just (V2 12530 14737)),("JDD",Nothing),("JDHMV",Just (V2 12155 13673)),("JDKQ",Nothing),("JDN",Nothing),("JDVM",Nothing),("JDVVCJ",Nothing),("JDWDPQ",Just (V2 13010 14385)),("JFCKT",Nothing),("JFR",Nothing),("JFVSS",Nothing),("JG",Nothing),("JGFSH",Nothing),("JGRJ",Nothing),("JH",Nothing),("JHFWMK",Nothing),("JJ",Just (V2 13297 12806)),("JJR",Just (V2 12723 13798)),("JKB",Nothing),("JKFV",Nothing),("JKH",Just (V2 13643 12897)),("JKHF",Just (V2 12654 14714)),("JMPGT",Just (V2 12318 13516)),("JMWV",Nothing),("JNFWF",Nothing),("JNJ",Just (V2 12177 13498)),("JP",Nothing),("JPTG",Nothing),("JQD",Nothing),("JQGWWC",Just (V2 11898 14592)),("JQS",Nothing),("JQSJ",Nothing),("JQVF",Nothing),("JRCDR",Just (V2 12598 14635)),("JRGV",Nothing),("JRQTF",Just (V2 12430 13475)),("JSK",Nothing),("JSVRS",Nothing),("JTFRQ",Nothing),("JTKG",Just (V2 12696 13332)),("JTV",Nothing),("JVH",Nothing),("JVQSP",Nothing),("JVR",Nothing),("JWHQKT",Nothing),("KB",Nothing),("KBH",Nothing),("KBPP",Nothing),("KBWGC",Nothing),("KCFB",Nothing),("KCFP",Nothing),("KCH",Nothing),("KCRCT",Nothing),("KCRN",Nothing),("KCTMNM",Just (V2 12575 15575)),("KCWNF",Just (V2 12204 13417)),("KDGCRW",Nothing),("KGW",Nothing),("KGWHD",Nothing),("KHSK",Nothing),("KHTTB",Just (V2 12584 13866)),("KJ",Nothing),("KJBPJ",Nothing),("KJM",Nothing),("KJN",Nothing),("KK",Nothing),("KM",Just (V2 12861 15633)),("KMMKK",Nothing),("KMNBG",Just (V2 12260 14397)),("KN",Just (V2 13490 12979)),("KPKT",Nothing),("KQ",Nothing),("KQPDJG",Nothing),("KQSFPQ",Nothing),("KR",Nothing),("KRQ",Nothing),("KRWJMD",Just (V2 12531 13903)),("KTFWRM",Just (V2 12111 14679)),("KTHPRW",Nothing),("KTVGBC",Nothing),("KVSQ",Nothing),("KVT",Nothing),("KWD",Nothing),("KWK",Nothing),("KWKR",Nothing),("KWVG",Nothing),("MBK",Nothing),("MCBPF",Nothing),("MCG",Nothing),("MCWH",Just (V2 12819 12967)),("MDBPB",Just (V2 12430 13475)),("MDNJP",Just (V2 12430 13475)),("MDPB",Nothing),("MDRNT",Just (V2 12283 13978)),("MDSTK",Nothing),("MF",Just (V2 12438 14138)),("MFJ",Nothing),("MFMK",Nothing),("MGBN",Nothing),("MGS",Nothing),("MGT",Nothing),("MH",Nothing),("MHQGT",Just (V2 12255 14500)),("MK",Nothing),("MKBNW",Nothing),("MKTQ",Just (V2 13330 13053)),("MKVHQ",Nothing),("MM",Nothing),("MMMDGR",Nothing),("MMPN",Nothing),("MMPQTF",Nothing),("MN",Nothing),("MNBC",Nothing),("MP",Nothing),("MPSTJ",Nothing),("MRTJQ",Nothing),("MSFGH",Nothing),("MSV",Just (V2 11868 14414)),("MT",Nothing),("MTJC",Nothing),("MTKKKN",Just (V2 12296 14296)),("MTVDD",Just (V2 13408 13364)),("MVRM",Nothing),("MW",Nothing),("MWNMHW",Nothing),("MWSQH",Nothing),("NB",Nothing),("NCPM",Nothing),("NDN",Nothing),("NFKJ",Nothing),("NFMG",Nothing),("NFPWH",Just (V2 12614 13994)),("NGCNJ",Nothing),("NGDHR",Nothing),("NGPPDV",Just (V2 12761 13783)),("NGQTHT",Nothing),("NGT",Nothing),("NGW",Nothing),("NHH",Nothing),("NJ",Nothing),("NKRW",Nothing),("NKVMWF",Nothing),("NM",Nothing),("NMVCFK",Nothing),("NNT",Nothing),("NQ",Nothing),("NSFH",Nothing),("NSHJJH",Nothing),("NSHPGV",Nothing),("NSMVC",Nothing),("NSVJST",Nothing),("NT",Just (V2 12629 14539)),("NTGR",Nothing),("NV",Just (V2 12839 13932)),("NW",Just (V2 13386 13542)),("NWQJG",Just (V2 12847 14223)),("P",Nothing),("PBCGS",Nothing),("PBHCG",Just (V2 12876 14771)),("PBS",Nothing),("PBTJMC",Nothing),("PBWNQB",Nothing),("PC",Nothing),("PCC",Just (V2 12254 13509)),("PCCBN",Nothing),("PCWB",Nothing),("PD",Nothing),("PDMHC",Nothing),("PFMFGG",Nothing),("PFMKG",Just (V2 12148 13929)),("PFPS",Nothing),("PG",Nothing),("PGHVHJ",Nothing),("PHCVVJ",Nothing),("PHKBH",Nothing),("PHP",Just (V2 12655 14009)),("PHPJJM",Nothing),("PJGBK",Nothing),("PJKWN",Just (V2 13442 12920)),("PJQK",Just (V2 12768 14810)),("PJTW",Just (V2 13256 13226)),("PK",Nothing),("PKGKK",Just (V2 12165 13604)),("PKNKVS",Nothing),("PMVH",Nothing),("PNDVHG",Nothing),("PNPSDB",Just (V2 12533 14542)),("PNVFVM",Just (V2 12430 13475)),("PP",Nothing),("PPFCC",Nothing),("PPKB",Nothing),("PPT",Nothing),("PQRHMQ",Nothing),("PQWD",Just (V2 13041 13437)),("PQWWG",Just (V2 13166 14029)),("PR",Just (V2 12672 13751)),("PRMM",Nothing),("PRVHVC",Nothing),("PRVQR",Nothing),("PSDP",Nothing),("PTMWNW",Nothing),("PV",Nothing),("PVDC",Nothing),("PVJWPG",Nothing),("PWD",Nothing),("PWFCJ",Nothing),("PWK",Just (V2 12912 14181)),("QBC",Just (V2 12290 14297)),("QBF",Nothing),("QBJB",Just (V2 12155 13673)),("QBJDFR",Nothing),("QBMHTQ",Just (V2 12593 13956)),("QBNBKJ",Nothing),("QBQS",Nothing),("QC",Nothing),("QCB",Nothing),("QCFB",Nothing),("QCSCJ",Nothing),("QDKDD",Nothing),("QDTVHT",Just (V2 12900 15137)),("QF",Just (V2 12177 13498)),("QFDJV",Nothing),("QFHQT",Nothing),("QGMCN",Just (V2 11868 14414)),("QGS",Nothing),("QH",Nothing),("QHRT",Nothing),("QHWV",Nothing),("QJBGT",Nothing),("QKVGTK",Nothing),("QM",Nothing),("QMCK",Nothing),("QMF",Just (V2 12739 14274)),("QMJ",Nothing),("QMM",Nothing),("QMQT",Just (V2 13063 13089)),("QN",Nothing),("QNJ",Just (V2 12184 14703)),("QNJM",Nothing),("QNVG",Nothing),("QPBJCJ",Nothing),("QPD",Just (V2 12145 13746)),("QPF",Nothing),("QQM",Just (V2 12129 14859)),("QQPFRT",Just (V2 12150 13701)),("QRDWS",Nothing),("QRGRP",Nothing),("QS",Just (V2 12507 13406)),("QSBHJ",Just (V2 13106 13454)),("QT",Nothing),("QTDFT",Just (V2 13388 12774)),("QTFM",Nothing),("QTMQ",Nothing),("QTQSGR",Nothing),("QVF",Nothing),("QVKC",Nothing),("QVVMN",Just (V2 13060 15527)),("QVWW",Nothing),("QWG",Nothing),("QWSFB",Nothing),("QWSHR",Nothing),("QWWNRF",Just (V2 13285 15573)),("RBBDGK",Just (V2 12954 15313)),("RBBNHQ",Just (V2 12861 15633)),("RBH",Nothing),("RCH",Nothing),("RCN",Nothing),("RDRNRF",Nothing),("RGDKN",Nothing),("RGJTM",Just (V2 12451 14227)),("RH",Nothing),("RHCSBF",Nothing),("RHJ",Nothing),("RHPD",Nothing),("RJ",Nothing),("RJBPCB",Nothing),("RJTFM",Nothing),("RJWBDB",Nothing),("RK",Nothing),("RKVH",Nothing),("RMBGC",Nothing),("RMD",Nothing),("RMJFDW",Nothing),("RN",Nothing),("RNC",Just (V2 13261 15174)),("RNCH",Just (V2 12474 13768)),("RNH",Nothing),("RNV",Just (V2 12224 13618)),("RP",Nothing),("RPRVCR",Nothing),("RPRVHD",Nothing),("RPW",Nothing),("RQHJ",Nothing),("RQNPNV",Nothing),("RQNTK",Nothing),("RRH",Nothing),("RRNVH",Nothing),("RRTG",Nothing),("RSFSN",Nothing),("RSRG",Just (V2 12162 13613)),("RSVDN",Nothing),("RTNKBS",Nothing),("RVC",Nothing),("RWHKWM",Just (V2 13221 15632)),("RWNBK",Nothing),("RWPPFH",Just (V2 13643 12897)),("RWVHH",Just (V2 12222 13354)),("S",Nothing),("SGPK",Just (V2 12968 14092)),("SGQCS",Nothing),("SGQHV",Nothing),("SGR",Just (V2 12238 13494)),("SHS",Nothing),("SHVJ",Just (V2 12860 13176)),("SJDQ",Nothing),("SJQ",Just (V2 13274 13160)),("SJTPQ",Nothing),("SKRFR",Nothing),("SMGJJ",Nothing),("SMW",Just (V2 13394 13326)),("SMWKB",Nothing),("SN",Nothing),("SNFSQV",Nothing),("SNGBCF",Just (V2 12551 13613)),("SNWSF",Just (V2 12479 14003)),("SP",Nothing),("SPNSR",Nothing),("SPPGNT",Nothing),("SPWPH",Nothing),("SQCKSK",Nothing),("SQFQ",Just (V2 13096 15482)),("SQJVQ",Nothing),("SQMN",Nothing),("SQPGS",Nothing),("SRM",Nothing),("SRQJ",Nothing),("SRTRW",Nothing),("SSVQK",Just (V2 12222 13684)),("STQ",Nothing),("SVMHHC",Nothing),("SVW",Nothing),("TBGVM",Nothing),("TBM",Nothing),("TBSB",Nothing),("TC",Just (V2 12098 13498)),("TCD",Just (V2 13353 12993)),("TCT",Nothing),("TF",Nothing),("TFFCPP",Nothing),("TFRG",Nothing),("TG",Nothing),("TGF",Nothing),("TGP",Just (V2 12150 13701)),("THDD",Nothing),("TJCTFS",Nothing),("TJQJF",Nothing),("TJVDBV",Nothing),("TJVPNW",Nothing),("TNH",Nothing),("TNJR",Nothing),("TNQ",Nothing),("TPCRNS",Just (V2 12139 14867)),("TPN",Nothing),("TPNVR",Nothing),("TPQDJG",Nothing),("TQ",Nothing),("TRM",Nothing),("TSDTNQ",Just (V2 13181 14299)),("TSFHJ",Nothing),("TSHDNQ",Nothing),("TSHN",Nothing),("TSHP",Nothing),("TSJMHV",Just (V2 12398 14041)),("TSQTKH",Nothing),("TT",Nothing),("TTTFBP",Nothing),("TV",Just (V2 12614 13994)),("TVBNQ",Just (V2 13470 13423)),("TVSPNW",Nothing),("TWFBT",Nothing),("TWG",Nothing),("TWKDNK",Just (V2 12723 13798)),("V",Nothing),("VB",Nothing),("VBDFG",Nothing),("VBJDPQ",Nothing),("VBKKM",Just (V2 12092 14770)),("VBMQG",Just (V2 12232 13342)),("VBSJJT",Just (V2 12136 13681)),("VCCBB",Nothing),("VCKWFR",Just (V2 12801 13830)),("VCWGP",Just (V2 12451 14227)),("VD",Nothing),("VDTBV",Nothing),("VDVF",Nothing),("VFDTHK",Nothing),("VGGV",Nothing),("VGH",Nothing),("VGJRCK",Nothing),("VGR",Just (V2 12341 13443)),("VHRKHD",Nothing),("VJFFS",Nothing),("VJNQD",Nothing),("VJSCM",Nothing),("VMFH",Nothing),("VMJ",Just (V2 12318 13516)),("VMKVP",Nothing),("VMVM",Nothing),("VMVT",Just (V2 12424 13533)),("VMWV",Nothing),("VN",Just (V2 12693 13782)),("VNKN",Just (V2 12111 14679)),("VNQWNW",Nothing),("VNTM",Nothing),("VPB",Nothing),("VPRC",Nothing),("VQFWB",Just (V2 13089 13426)),("VRDRN",Nothing),("VRNGF",Nothing),("VRR",Nothing),("VRWNSN",Nothing),("VS",Nothing),("VSGF",Nothing),("VSGR",Just (V2 13404 14519)),("VSKGQ",Nothing),("VTNDC",Nothing),("VTPCNG",Nothing),("VTVTH",Nothing),("VVH",Nothing),("VW",Nothing),("VWD",Nothing),("VWFMQ",Nothing),("VWS",Just (V2 12326 13287)),("WB",Just (V2 12337 14389)),("WBC",Nothing),("WBPJN",Just (V2 12993 14902)),("WCJGNS",Nothing),("WCNT",Just (V2 12348 13491)),("WCSR",Nothing),("WD",Nothing),("WDCDN",Nothing),("WDH",Just (V2 12999 13939)),("WDQPC",Nothing),("WDWF",Nothing),("WFBJK",Just (V2 12080 14034)),("WFFC",Nothing),("WFFMWK",Just (V2 13211 13301)),("WFGP",Nothing),("WFHGC",Nothing),("WFSGT",Just (V2 11772 13664)),("WGD",Nothing),("WGRM",Nothing),("WGRTF",Nothing),("WHC",Nothing),("WHWM",Just (V2 13057 15387)),("WHWR",Nothing),("WJBPD",Nothing),("WJND",Nothing),("WJPN",Nothing),("WKQHW",Just (V2 13160 15035)),("WMB",Nothing),("WMP",Nothing),("WNHKH",Nothing),("WPBG",Nothing),("WPQBW",Nothing),("WQ",Nothing),("WQF",Nothing),("WQT",Nothing),("WRD",Just (V2 12686 14237)),("WRV",Just (V2 12644 14461)),("WS",Just (V2 12968 14092)),("WSCHPV",Nothing),("WTGBV",Nothing),("WTSHQR",Nothing),("WV",Nothing),("WVC",Just (V2 12862 13246)),("WVF",Nothing),("WVH",Just (V2 12677 13767)),("WVHBV",Nothing),("WVNB",Just (V2 12776 12688)),("WW",Just (V2 11851 14495)),("WWCQ",Nothing),("WWK",Nothing),("X",Nothing)]

-- eval' :: Map LocationID [LocationInstr] -> LocationID -> V2 Int
-- eval' m = go Set.empty
--   where
--     revM = reverseMap m

--     go seenSet locID
--       = let seenSet' = Set.insert locID seenSet
--         in traceShow seenSet $ traceShow locID $ case m Map.!? locID of
--              Just instrs | instrs |> filter (getLocationIDs .> all (`Set.notMember` seenSet)) |> notNull
--                -> instrs
--                   |> traceShow ("fwd: " ++ locID)
--                   |> filter (getLocationIDs .> all (`Set.member` seenSet) .> not)
--                   |> traceShowId
--                   |> map (\case Absolute pos -> Just pos
--                                 Relative dPos locID' -> Just (go seenSet' locID' + dPos)
--                                 Between locID1 locID2
--                                   -> Just (fmap (`div` 2)
--                                                 (go seenSet' locID1 + go seenSet' locID2)))
--                   |> traceShowId
--                   |> choice
--                   |> fromJust

--              _ -> traceShow ("try bwd: " ++ locID) $ case revM Map.!? locID of
--                Just instrs
--                  -> instrs
--                     |> traceShow ("bwd: " ++ locID)
--                     |> filter (getLocationIDs' .> all (`Set.member` seenSet) .> not)
--                     |> traceShowId
--                     |> map (\case RelativeRev dPos locID' -> Just (go seenSet' locID' + negate dPos)
--                                   BetweenRev locID1 locID2
--                                     -> Just (2 *^ go seenSet' locID1 - go seenSet' locID2))
--                     |> traceShowId
--                     |> choice
--                     |> fromJust
--                _ -> error ("locID: " ++ locID)


-- eval' :: Map LocationID [LocationInstr] -> LocationID -> V2 Int
-- eval' m = go Set.empty
--   where
--     revM = reverseMap m

--     go seenSet locID
--       = let seenSet' = Set.insert locID seenSet
--         in traceShow seenSet $ traceShow locID $ case m Map.!? locID of
--              Just instrs | instrs |> filter (getLocationIDs .> all (`Set.notMember` seenSet)) |> notNull
--                -> instrs
--                   |> traceShow ("fwd: " ++ locID)
--                   |> filter (getLocationIDs .> all (`Set.notMember` seenSet))
--                   |> traceShowId
--                   |> map (\case Absolute pos -> Just pos
--                                 Relative dPos locID' -> Just (go seenSet' locID' + dPos)
--                                 Between locID1 locID2
--                                   -> Just (fmap (`div` 2)
--                                                 (go seenSet' locID1 + go seenSet' locID2)))
--                   |> traceShowId
--                   |> choice
--                   |> fromJust

--              _ -> traceShow ("try bwd: " ++ locID) $ case revM Map.!? locID of
--                Just instrs
--                  -> instrs
--                     |> traceShow ("bwd: " ++ locID)
--                     |> filter (getLocationIDs' .> all (`Set.notMember` seenSet))
--                     |> traceShowId
--                     |> map (\case RelativeRev dPos locID' -> Just (go seenSet' locID' + negate dPos)
--                                   BetweenRev locID1 locID2
--                                     -> Just (2 *^ go seenSet' locID1 - go seenSet' locID2))
--                     |> traceShowId
--                     |> choice
--                     |> fromJust
--                _ -> error ("locID: " ++ locID)

-----------
-- Debug --
-----------

makeDependencyGraph :: Map LocationID [LocationInstr] -> Gr LocationID ()
makeDependencyGraph m = FGL.mkGraph nodes edges
  where
    nodes :: [LNode LocationID]
    nodes = zipWith (,) [0..] (uniqueLocIDs m)

    locsToNodes = nodes
                  |> map swap
                  |> Map.fromList

    edges :: [UEdge]
    edges = m
            |> Map.toList
            |> concatMap (\(src, instrs)
                            -> instrs
                               |> concatMap getLocationIDs
                               |> map (\locID -> ( locsToNodes Map.! src
                                                 , locsToNodes Map.! locID
                                                 , ()
                                                 )))


makeGraphSVG :: IO ()
makeGraphSVG = do
  m <- runDay 7 (parseInput inputP')
  writeFile "egGraph.dot" (showDot (fglToDot (makeDependencyGraph m)))
  callCommand "dot -T svg -o egGraph.svg egGraph.dot"

makePrunedGraphSVG :: IO ()
makePrunedGraphSVG = do
  m <- runDay 7 (parseInput inputP' .> removeDeadEnds "X")
  writeFile "egPrunedGraph.dot" (showDot (fglToDot (makeDependencyGraph m)))
  callCommand "dot -T svg -o egPrunedGraph.svg egPrunedGraph.dot"
