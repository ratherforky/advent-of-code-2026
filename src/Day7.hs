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
import Data.Maybe (mapMaybe, fromJust, isJust, isNothing)
import Debug.Trace (traceShowId, traceShow)
import qualified Data.Set as Set
import Data.Set (Set)
import Control.Monad (join)
import Data.Functor ((<&>))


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

uniqueLocIDs :: Map LocationID LocationInstr -> [LocationID]
uniqueLocIDs
  = fmap getLocationIDs
 .> Map.toList
--  .> concatMap (uncurry (:))
 .> concatMap snd
 .> nub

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
eval' m locIdInit
  = converge (stepLocMap .> (\lm -> traceShow (unknownLocs lm) lm)) (Map.fromList (map (, Nothing) allLocationIDs)) Map.! locIdInit
    |> fromJust
  where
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
             Nothing -> findLocFwd locId <|> findLocBwd locId
           )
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

egLocMap :: Map String (Maybe (V2 Int))
egLocMap = Map.fromList [("B",Nothing),("BB",Nothing),("BBK",Nothing),("BCB",Just (V2 16314 14916)),("BCBF",Just (V2 15639 14351)),("BCCNF",Nothing),("BCH",Nothing),("BDBJDV",Nothing),("BF",Nothing),("BFCQ",Nothing),("BFKCBT",Just (V2 15717 13912)),("BFNCN",Just (V2 15498 14759)),("BFP",Nothing),("BGBVGF",Nothing),("BGJ",Nothing),("BH",Just (V2 13207 14452)),("BHCHWT",Nothing),("BHMCJ",Nothing),("BHMD",Just (V2 12581 14660)),("BHS",Nothing),("BJ",Nothing),("BJDG",Nothing),("BJFW",Just (V2 16088 14410)),("BK",Just (V2 12150 13701)),("BKDD",Nothing),("BKHP",Nothing),("BKP",Just (V2 12327 13380)),("BKQCR",Nothing),("BKWGHB",Nothing),("BM",Just (V2 12374 14378)),("BMCD",Just (V2 15628 13803)),("BMH",Just (V2 14993 13934)),("BMP",Nothing),("BMS",Nothing),("BMTSVV",Nothing),("BNDGW",Nothing),("BNNCFS",Nothing),("BNSN",Just (V2 14880 13877)),("BP",Nothing),("BPQKFV",Just (V2 13060 15527)),("BPRRHF",Nothing),("BQC",Nothing),("BQF",Nothing),("BQJQJQ",Nothing),("BQMMV",Just (V2 15608 14541)),("BQNDM",Just (V2 12129 14859)),("BQQN",Nothing),("BR",Just (V2 15945 14593)),("BRJBP",Nothing),("BSBB",Just (V2 13422 13402)),("BSRMWW",Nothing),("BTFRPV",Nothing),("BVBNN",Nothing),("BVFQR",Just (V2 13067 13168)),("BVKN",Nothing),("BVMR",Nothing),("BVNJCT",Nothing),("BWBV",Nothing),("BWJK",Nothing),("BWJSCN",Nothing),("BWVDJN",Nothing),("C",Nothing),("CBKM",Nothing),("CBKVMD",Nothing),("CCJW",Nothing),("CCP",Nothing),("CDNF",Just (V2 12498 14036)),("CFFP",Nothing),("CGJPMR",Nothing),("CGPPJ",Just (V2 15929 15202)),("CH",Just (V2 12901 13385)),("CHBWTC",Nothing),("CHN",Just (V2 15752 14589)),("CJGQG",Just (V2 15521 15056)),("CJVMHF",Nothing),("CJW",Nothing),("CK",Just (V2 12748 15591)),("CKBQ",Nothing),("CKMP",Nothing),("CKNS",Nothing),("CM",Nothing),("CMF",Just (V2 12998 13790)),("CMJ",Nothing),("CMKM",Just (V2 15424 14793)),("CNBP",Nothing),("CP",Nothing),("CPT",Just (V2 12318 13439)),("CQRMT",Just (V2 12082 13966)),("CRFD",Nothing),("CSFVVF",Nothing),("CSW",Nothing),("CTFF",Nothing),("CTNSRS",Nothing),("CV",Nothing),("CVRD",Nothing),("CVTNMH",Nothing),("CVWVG",Nothing),("CWDHBG",Just (V2 12952 13205)),("CWDQ",Nothing),("CWFBW",Nothing),("CWPP",Just (V2 16162 14495)),("CWQQS",Nothing),("CWSMJ",Nothing),("D",Just (V2 12735 13741)),("DBHF",Nothing),("DBHJ",Nothing),("DBSJ",Nothing),("DBSQJK",Just (V2 13648 12608)),("DC",Nothing),("DCF",Nothing),("DCJR",Nothing),("DD",Just (V2 13366 13401)),("DDDWB",Just (V2 13103 14401)),("DFJ",Nothing),("DFN",Nothing),("DG",Just (V2 15058 13744)),("DGBH",Nothing),("DHHVFG",Nothing),("DHT",Nothing),("DJBHC",Nothing),("DKKRM",Just (V2 16280 14282)),("DKSKJ",Nothing),("DKWG",Nothing),("DKWWS",Nothing),("DM",Nothing),("DMBFRT",Just (V2 16080 14738)),("DMWGTG",Just (V2 15074 13884)),("DN",Nothing),("DNFJRN",Nothing),("DNTNJ",Nothing),("DP",Just (V2 12588 13365)),("DPJPPV",Nothing),("DPKQGF",Just (V2 13297 12806)),("DPP",Nothing),("DPPJJ",Nothing),("DQM",Just (V2 13169 13882)),("DRCBN",Nothing),("DRFG",Just (V2 15738 15047)),("DRRWBM",Just (V2 16167 13980)),("DS",Nothing),("DSQ",Nothing),("DSQMQ",Nothing),("DT",Just (V2 12768 14810)),("DTC",Nothing),("DTG",Nothing),("DTHKT",Just (V2 13194 13868)),("DV",Nothing),("DVDS",Nothing),("DW",Just (V2 13340 13260)),("DWFCWH",Nothing),("DWTR",Nothing),("DWWM",Nothing),("F",Just (V2 15680 14650)),("FBFBBF",Nothing),("FBHTS",Just (V2 14982 13758)),("FBMKNP",Nothing),("FC",Nothing),("FCFQD",Nothing),("FD",Nothing),("FFB",Nothing),("FFNN",Nothing),("FGKR",Nothing),("FGMHM",Nothing),("FGS",Nothing),("FGTJW",Nothing),("FHBK",Just (V2 15794 14466)),("FHMJFS",Nothing),("FHNC",Nothing),("FHSQGG",Just (V2 15468 14408)),("FHVDR",Nothing),("FJCSST",Just (V2 15511 14277)),("FJD",Nothing),("FJM",Nothing),("FJNDJM",Nothing),("FK",Nothing),("FKBR",Nothing),("FKFQ",Just (V2 11513 13693)),("FKKJ",Nothing),("FKNB",Nothing),("FKTCGJ",Just (V2 12999 13939)),("FM",Just (V2 15415 13559)),("FMN",Just (V2 12761 13783)),("FMS",Just (V2 12531 13903)),("FMWMDG",Nothing),("FN",Nothing),("FNBR",Nothing),("FNK",Nothing),("FNKC",Just (V2 15413 13566)),("FNTN",Nothing),("FQBJQH",Just (V2 16057 13942)),("FQBMJ",Just (V2 12683 14001)),("FQVS",Nothing),("FQW",Nothing),("FR",Nothing),("FRJNGH",Just (V2 12999 14603)),("FRKDJ",Nothing),("FS",Nothing),("FSGWDR",Nothing),("FSSGVV",Nothing),("FT",Nothing),("FTKPRM",Nothing),("FVF",Nothing),("FVQHP",Just (V2 12917 15714)),("FWCH",Nothing),("FWFJ",Nothing),("FWHQW",Nothing),("FWP",Nothing),("G",Nothing),("GB",Nothing),("GBPB",Nothing),("GC",Nothing),("GCQGTT",Nothing),("GCRHQW",Nothing),("GCSBVT",Just (V2 16548 15094)),("GCSPJC",Nothing),("GDJ",Just (V2 11868 14414)),("GDJSJG",Nothing),("GDKHV",Nothing),("GDNVMG",Just (V2 12451 14227)),("GFCF",Just (V2 15170 14146)),("GFJRTF",Just (V2 15565 14233)),("GGDHS",Nothing),("GHB",Nothing),("GHHWC",Nothing),("GHKNR",Nothing),("GHM",Nothing),("GHVB",Just (V2 16307 14453)),("GJ",Just (V2 15602 14292)),("GJBHTW",Nothing),("GJSRG",Nothing),("GK",Nothing),("GKGJQG",Nothing),("GKKDG",Nothing),("GKVD",Nothing),("GM",Nothing),("GMGBK",Nothing),("GMHFNT",Just (V2 15504 14431)),("GMHKCC",Just (V2 12587 14318)),("GMV",Nothing),("GMVW",Just (V2 16667 13777)),("GN",Nothing),("GNMJ",Just (V2 15593 14562)),("GNRW",Nothing),("GNTSDT",Just (V2 12681 13450)),("GPBWF",Nothing),("GPPQ",Nothing),("GPTBSK",Nothing),("GPV",Nothing),("GQ",Just (V2 16425 14423)),("GQPRKQ",Nothing),("GR",Nothing),("GRGTK",Just (V2 15968 14241)),("GRPKCF",Nothing),("GRQ",Just (V2 15359 14463)),("GS",Nothing),("GSBP",Nothing),("GSTW",Nothing),("GSVWF",Nothing),("GT",Nothing),("GTKS",Nothing),("GTTF",Nothing),("GVBRKG",Nothing),("GVQMV",Just (V2 12171 13551)),("GW",Just (V2 15968 14431)),("GWKWP",Nothing),("GWMWFT",Nothing),("H",Just (V2 15558 14410)),("HC",Nothing),("HCHJG",Nothing),("HCJC",Just (V2 16097 14112)),("HCSG",Nothing),("HCWQ",Just (V2 12509 13420)),("HD",Nothing),("HDKDM",Nothing),("HDNMMB",Just (V2 15376 14457)),("HDVFMD",Nothing),("HDWW",Nothing),("HF",Just (V2 15967 14512)),("HFDR",Nothing),("HFM",Nothing),("HFN",Nothing),("HFQ",Nothing),("HFWQVC",Nothing),("HGJBWD",Nothing),("HGNJV",Just (V2 12748 15591)),("HH",Nothing),("HHJP",Just (V2 15709 14710)),("HHNP",Nothing),("HJSF",Nothing),("HK",Just (V2 16209 14308)),("HMF",Just (V2 12804 14010)),("HMRWS",Nothing),("HNNBK",Nothing),("HNVWGS",Nothing),("HPDB",Nothing),("HPDNT",Nothing),("HPQNV",Just (V2 13274 13160)),("HQWGMM",Nothing),("HRCD",Just (V2 12355 13664)),("HRMR",Nothing),("HS",Just (V2 13691 12650)),("HTF",Nothing),("HTWGW",Nothing),("HVC",Nothing),("J",Just (V2 16089 14311)),("JB",Just (V2 15532 14642)),("JCSWFM",Just (V2 13032 13938)),("JCT",Nothing),("JCV",Just (V2 12530 14737)),("JD",Nothing),("JDBMHQ",Nothing),("JDD",Nothing),("JDHMV",Just (V2 12155 13673)),("JDKQ",Nothing),("JDN",Nothing),("JDVM",Nothing),("JDVVCJ",Nothing),("JDWDPQ",Just (V2 13010 14385)),("JF",Just (V2 14926 13736)),("JFCKT",Nothing),("JFKP",Just (V2 15021 13872)),("JFR",Nothing),("JFVSS",Nothing),("JG",Nothing),("JGFSH",Nothing),("JGRJ",Nothing),("JGWC",Just (V2 15415 14465)),("JH",Nothing),("JHFWMK",Nothing),("JJ",Just (V2 13297 12806)),("JJR",Just (V2 12723 13798)),("JKB",Nothing),("JKFV",Nothing),("JKH",Just (V2 13643 12897)),("JKHF",Just (V2 12654 14714)),("JMPGT",Just (V2 12318 13516)),("JMWV",Nothing),("JNFWF",Nothing),("JNJ",Just (V2 12177 13498)),("JP",Nothing),("JPJQT",Just (V2 12919 12888)),("JPTG",Nothing),("JQ",Just (V2 15381 14619)),("JQD",Nothing),("JQGWWC",Just (V2 11898 14592)),("JQS",Nothing),("JQSJ",Nothing),("JQVF",Nothing),("JR",Just (V2 15392 14391)),("JRCDR",Just (V2 12598 14635)),("JRGV",Nothing),("JRQTF",Just (V2 12430 13475)),("JRWCSR",Just (V2 16017 14537)),("JSK",Nothing),("JSVRS",Nothing),("JTFRQ",Nothing),("JTKG",Just (V2 12696 13332)),("JTPPVN",Just (V2 14978 13622)),("JTV",Nothing),("JV",Just (V2 14875 14001)),("JVH",Nothing),("JVQSP",Nothing),("JVR",Nothing),("JWHQKT",Nothing),("K",Just (V2 15445 14771)),("KB",Nothing),("KBGPMS",Nothing),("KBH",Nothing),("KBPP",Nothing),("KBWGC",Nothing),("KCFB",Nothing),("KCFP",Nothing),("KCH",Nothing),("KCRCT",Nothing),("KCRN",Nothing),("KCTMNM",Just (V2 12575 15575)),("KCWNF",Just (V2 12204 13417)),("KDGCRW",Nothing),("KFHTTF",Just (V2 14704 13858)),("KGSKFH",Just (V2 16127 14809)),("KGW",Nothing),("KGWHD",Nothing),("KH",Just (V2 15105 14151)),("KHSK",Nothing),("KHTTB",Just (V2 12584 13866)),("KJ",Nothing),("KJBPJ",Nothing),("KJM",Nothing),("KJN",Nothing),("KK",Nothing),("KKJBP",Just (V2 15270 14527)),("KM",Just (V2 12861 15633)),("KMMKK",Nothing),("KMNBG",Just (V2 12260 14397)),("KMPTVD",Just (V2 16137 14282)),("KN",Just (V2 13490 12979)),("KPKT",Nothing),("KQ",Nothing),("KQPDJG",Nothing),("KQPQR",Just (V2 15401 14543)),("KQSFPQ",Nothing),("KR",Nothing),("KRQ",Nothing),("KRWJMD",Just (V2 12531 13903)),("KTFWRM",Just (V2 12111 14679)),("KTHPRW",Nothing),("KTMQ",Just (V2 15456 14548)),("KTQGVJ",Nothing),("KTVGBC",Nothing),("KV",Just (V2 15859 14328)),("KVSQ",Nothing),("KVT",Nothing),("KWBDH",Nothing),("KWD",Nothing),("KWK",Nothing),("KWKR",Nothing),("KWVG",Nothing),("M",Just (V2 15919 14397)),("MBK",Nothing),("MBTV",Just (V2 15154 14316)),("MCBPF",Nothing),("MCG",Nothing),("MCQ",Just (V2 15532 14559)),("MCWH",Just (V2 12819 12967)),("MDBPB",Just (V2 12430 13475)),("MDNJP",Just (V2 12430 13475)),("MDPB",Nothing),("MDRNT",Just (V2 12283 13978)),("MDSTK",Nothing),("MDTKMF",Nothing),("MF",Just (V2 12438 14138)),("MFJ",Nothing),("MFMK",Nothing),("MGBN",Nothing),("MGS",Nothing),("MGT",Nothing),("MH",Nothing),("MHQGT",Just (V2 12255 14500)),("MHT",Just (V2 16223 14270)),("MJHR",Nothing),("MK",Nothing),("MKBNW",Nothing),("MKJP",Nothing),("MKTQ",Just (V2 13330 13053)),("MKVHQ",Nothing),("MM",Nothing),("MMMDGR",Nothing),("MMPN",Nothing),("MMPQTF",Nothing),("MN",Nothing),("MNBC",Nothing),("MNM",Just (V2 15038 13780)),("MNVH",Nothing),("MP",Nothing),("MPSTJ",Nothing),("MPTRKK",Just (V2 12496 13763)),("MQ",Just (V2 15591 13856)),("MQFMSN",Just (V2 11573 14131)),("MRTJQ",Nothing),("MSBTN",Just (V2 15673 14568)),("MSFGH",Nothing),("MST",Just (V2 15289 13929)),("MSV",Just (V2 11868 14414)),("MT",Nothing),("MTJC",Nothing),("MTKKKN",Just (V2 12296 14296)),("MTVDD",Just (V2 13408 13364)),("MVM",Just (V2 15028 13821)),("MVRM",Nothing),("MW",Nothing),("MWCQQR",Just (V2 14997 14261)),("MWNMHW",Nothing),("MWSQH",Nothing),("N",Just (V2 15991 14443)),("NB",Nothing),("NCPM",Nothing),("NDN",Nothing),("NFKJ",Nothing),("NFMG",Nothing),("NFNSK",Just (V2 16398 14069)),("NFPWH",Just (V2 12614 13994)),("NGBBGP",Just (V2 15368 14967)),("NGCNJ",Nothing),("NGDHR",Nothing),("NGPPDV",Just (V2 12761 13783)),("NGQTHT",Nothing),("NGT",Nothing),("NGVKM",Just (V2 16596 14519)),("NGW",Nothing),("NHBS",Just (V2 16268 14005)),("NHH",Nothing),("NJ",Nothing),("NKRW",Nothing),("NKVMWF",Nothing),("NM",Nothing),("NMVCFK",Nothing),("NNCVCD",Nothing),("NNFHJ",Just (V2 15248 14389)),("NNMHN",Just (V2 13189 15372)),("NNT",Nothing),("NQ",Nothing),("NQWCJ",Nothing),("NRJC",Just (V2 15267 13971)),("NRPCB",Nothing),("NS",Just (V2 15764 14690)),("NSFH",Nothing),("NSHJJH",Nothing),("NSHPGV",Nothing),("NSMVC",Nothing),("NSVJST",Nothing),("NT",Just (V2 12629 14539)),("NTGR",Nothing),("NV",Just (V2 12839 13932)),("NW",Just (V2 13386 13542)),("NWM",Just (V2 15362 14555)),("NWQJG",Just (V2 12847 14223)),("P",Nothing),("PBCGS",Nothing),("PBHCG",Just (V2 12876 14771)),("PBS",Nothing),("PBTDK",Nothing),("PBTJMC",Nothing),("PBWNQB",Nothing),("PC",Nothing),("PCC",Just (V2 12254 13509)),("PCCBN",Nothing),("PCSW",Just (V2 14892 13821)),("PCWB",Nothing),("PD",Nothing),("PDMHC",Nothing),("PF",Just (V2 16053 14195)),("PFMFGG",Nothing),("PFMKG",Just (V2 12148 13929)),("PFPS",Nothing),("PG",Nothing),("PGHVHJ",Nothing),("PGPKQ",Just (V2 15802 14776)),("PGVB",Just (V2 15689 14715)),("PH",Just (V2 15671 14585)),("PHCVVJ",Nothing),("PHKBH",Nothing),("PHP",Just (V2 12655 14009)),("PHPJJM",Nothing),("PJGBK",Nothing),("PJKM",Just (V2 16242 14997)),("PJKWN",Just (V2 13442 12920)),("PJQK",Just (V2 12768 14810)),("PJTW",Just (V2 13256 13226)),("PK",Nothing),("PKGKK",Just (V2 12165 13604)),("PKNKVS",Nothing),("PMPSTN",Just (V2 15722 14670)),("PMVH",Nothing),("PMVRJH",Just (V2 15093 14507)),("PNDVHG",Nothing),("PNPSDB",Just (V2 12533 14542)),("PNVFVM",Just (V2 12430 13475)),("PP",Nothing),("PPFCC",Nothing),("PPKB",Nothing),("PPT",Nothing),("PQRHMQ",Nothing),("PQWD",Just (V2 13041 13437)),("PQWWG",Just (V2 13166 14029)),("PR",Just (V2 12672 13751)),("PRMM",Nothing),("PRVHVC",Nothing),("PRVQR",Nothing),("PS",Just (V2 15674 14127)),("PSDP",Nothing),("PSNN",Just (V2 15542 15113)),("PTMWNW",Nothing),("PTNB",Just (V2 15879 14222)),("PV",Nothing),("PVDC",Nothing),("PVJWPG",Nothing),("PVNC",Just (V2 15579 14823)),("PWD",Nothing),("PWFCJ",Nothing),("PWK",Just (V2 12912 14181)),("PWQCKN",Just (V2 15415 14479)),("Q",Just (V2 15525 14362)),("QBC",Just (V2 12290 14297)),("QBF",Nothing),("QBJB",Just (V2 12155 13673)),("QBJDFR",Nothing),("QBMHTQ",Just (V2 12593 13956)),("QBNBKJ",Nothing),("QBQS",Nothing),("QC",Nothing),("QCB",Nothing),("QCFB",Nothing),("QCSCJ",Nothing),("QDKDD",Nothing),("QDQ",Just (V2 15582 14569)),("QDTVHT",Just (V2 12900 15137)),("QDV",Just (V2 15582 14586)),("QF",Just (V2 12177 13498)),("QFDJV",Nothing),("QFHQT",Nothing),("QFJBQS",Just (V2 15924 14190)),("QGCWDD",Just (V2 15619 14406)),("QGMCN",Just (V2 11868 14414)),("QGS",Nothing),("QH",Nothing),("QHRT",Nothing),("QHWV",Nothing),("QJBGT",Nothing),("QJW",Just (V2 15907 13912)),("QKVBM",Just (V2 15607 14089)),("QKVGTK",Nothing),("QM",Nothing),("QMCK",Nothing),("QMF",Just (V2 12739 14274)),("QMJ",Nothing),("QMM",Nothing),("QMQT",Just (V2 13063 13089)),("QN",Nothing),("QNJ",Just (V2 12184 14703)),("QNJM",Nothing),("QNVG",Nothing),("QPBJCJ",Nothing),("QPD",Just (V2 12145 13746)),("QPF",Nothing),("QQM",Just (V2 12129 14859)),("QQPFRT",Just (V2 12150 13701)),("QRB",Nothing),("QRDWS",Nothing),("QRGRP",Nothing),("QS",Just (V2 12507 13406)),("QSBHJ",Just (V2 13106 13454)),("QT",Nothing),("QTBFH",Nothing),("QTDFT",Just (V2 13388 12774)),("QTFM",Nothing),("QTMQ",Nothing),("QTQSGR",Nothing),("QTTJTH",Just (V2 16691 13763)),("QVF",Nothing),("QVKC",Nothing),("QVVMN",Just (V2 13060 15527)),("QVWW",Nothing),("QWG",Nothing),("QWSFB",Nothing),("QWSHR",Nothing),("QWWNRF",Just (V2 13285 15573)),("R",Just (V2 15198 13459)),("RBBDGK",Just (V2 12954 15313)),("RBBNHQ",Just (V2 12861 15633)),("RBH",Nothing),("RCH",Nothing),("RCN",Nothing),("RCSVR",Just (V2 15666 14413)),("RDRNRF",Nothing),("RFT",Just (V2 15404 14458)),("RGDKN",Nothing),("RGJTM",Just (V2 12451 14227)),("RGRQCH",Just (V2 15087 13775)),("RH",Nothing),("RHBCF",Just (V2 15084 14506)),("RHCSBF",Nothing),("RHJ",Nothing),("RHMG",Just (V2 14988 13855)),("RHPD",Nothing),("RJ",Nothing),("RJBPCB",Nothing),("RJTFM",Nothing),("RJWBDB",Nothing),("RK",Nothing),("RKVH",Nothing),("RMBGC",Nothing),("RMD",Nothing),("RMJFDW",Nothing),("RN",Nothing),("RNC",Just (V2 13261 15174)),("RNCH",Just (V2 12474 13768)),("RNH",Nothing),("RNTWF",Nothing),("RNV",Just (V2 12224 13618)),("RNVGT",Nothing),("RP",Nothing),("RPRHDC",Just (V2 15301 14557)),("RPRVCR",Nothing),("RPRVHD",Nothing),("RPW",Nothing),("RQHJ",Nothing),("RQNPNV",Nothing),("RQNTK",Nothing),("RRH",Nothing),("RRNVH",Nothing),("RRTG",Nothing),("RSFSN",Nothing),("RSQ",Just (V2 15387 14890)),("RSRG",Just (V2 12162 13613)),("RSVDN",Nothing),("RTNKBS",Nothing),("RTQ",Just (V2 15238 14057)),("RVC",Nothing),("RWHKWM",Just (V2 13221 15632)),("RWNBK",Nothing),("RWP",Just (V2 12842 13971)),("RWPPFH",Just (V2 13643 12897)),("RWVHH",Just (V2 12222 13354)),("S",Nothing),("SCBRB",Just (V2 15553 15007)),("SCC",Just (V2 15828 14395)),("SCDQSW",Just (V2 15195 14957)),("SDHNC",Just (V2 15728 14429)),("SDWFK",Nothing),("SF",Just (V2 15713 14169)),("SFMGNS",Just (V2 15616 14199)),("SGPK",Just (V2 12968 14092)),("SGQCS",Nothing),("SGQHV",Nothing),("SGR",Just (V2 12238 13494)),("SHOVEL",Just (V2 15512 14274)),("SHS",Nothing),("SHVJ",Just (V2 12860 13176)),("SJ",Just (V2 15330 14510)),("SJDQ",Nothing),("SJQ",Just (V2 13274 13160)),("SJTPQ",Nothing),("SKRFR",Nothing),("SKRNP",Just (V2 15448 14650)),("SMGJJ",Nothing),("SMW",Just (V2 13394 13326)),("SMWKB",Nothing),("SN",Nothing),("SNBHCM",Just (V2 15956 13977)),("SNFSQV",Nothing),("SNGBCF",Just (V2 12551 13613)),("SNJ",Nothing),("SNWSF",Just (V2 12479 14003)),("SP",Nothing),("SPMTPS",Just (V2 15374 14524)),("SPNSR",Nothing),("SPPGNT",Nothing),("SPWPH",Nothing),("SQCKSK",Nothing),("SQFQ",Just (V2 13096 15482)),("SQJVQ",Nothing),("SQMN",Nothing),("SQMNJV",Just (V2 15529 14325)),("SQPGS",Nothing),("SRM",Nothing),("SRQJ",Nothing),("SRTRW",Nothing),("SSVQK",Just (V2 12222 13684)),("STQ",Nothing),("SVJHRV",Just (V2 15321 13837)),("SVMHHC",Nothing),("SVW",Nothing),("SWWC",Just (V2 16210 14191)),("T",Just (V2 15368 14443)),("TBGVM",Nothing),("TBJ",Just (V2 15503 14530)),("TBM",Nothing),("TBSB",Nothing),("TC",Just (V2 12098 13498)),("TCD",Just (V2 13353 12993)),("TCT",Nothing),("TF",Nothing),("TFFCPP",Nothing),("TFRG",Nothing),("TG",Nothing),("TGF",Nothing),("TGP",Just (V2 12150 13701)),("THDD",Nothing),("TJ",Just (V2 15749 14483)),("TJCTFS",Nothing),("TJQJF",Nothing),("TJVDBV",Nothing),("TJVPNW",Nothing),("TNH",Nothing),("TNJR",Nothing),("TNQ",Nothing),("TPCRNS",Just (V2 12139 14867)),("TPN",Nothing),("TPNVR",Nothing),("TPQDJG",Nothing),("TQ",Nothing),("TQM",Nothing),("TRM",Nothing),("TSDTNQ",Just (V2 13181 14299)),("TSFHJ",Nothing),("TSHDNQ",Nothing),("TSHN",Nothing),("TSHP",Nothing),("TSJMHV",Just (V2 12398 14041)),("TSQTKH",Nothing),("TT",Nothing),("TTTFBP",Nothing),("TV",Just (V2 12614 13994)),("TVBNQ",Just (V2 13470 13423)),("TVPKB",Nothing),("TVSPNW",Nothing),("TWFBT",Nothing),("TWG",Nothing),("TWKDNK",Just (V2 12723 13798)),("TWV",Nothing),("V",Nothing),("VB",Nothing),("VBDFG",Nothing),("VBJDPQ",Nothing),("VBKKM",Just (V2 12092 14770)),("VBMQG",Just (V2 12232 13342)),("VBPK",Nothing),("VBSJJT",Just (V2 12136 13681)),("VCCBB",Nothing),("VCKWFR",Just (V2 12801 13830)),("VCWGP",Just (V2 12451 14227)),("VD",Nothing),("VDBW",Nothing),("VDDCMN",Just (V2 15628 13673)),("VDTBV",Nothing),("VDVF",Nothing),("VDVNDM",Just (V2 15479 14537)),("VF",Just (V2 15278 13950)),("VFDTHK",Nothing),("VFTK",Nothing),("VGGV",Nothing),("VGH",Nothing),("VGJRCK",Nothing),("VGR",Just (V2 12341 13443)),("VHRKHD",Nothing),("VJFFS",Nothing),("VJNQD",Nothing),("VJSCM",Nothing),("VKH",Just (V2 15423 14645)),("VMFH",Nothing),("VMJ",Just (V2 12318 13516)),("VMKVP",Nothing),("VMVM",Nothing),("VMVT",Just (V2 12424 13533)),("VMWV",Nothing),("VN",Just (V2 12693 13782)),("VNKN",Just (V2 12111 14679)),("VNQWNW",Nothing),("VNTM",Nothing),("VPB",Nothing),("VPRC",Nothing),("VPSMCF",Just (V2 15258 14576)),("VQFWB",Just (V2 13089 13426)),("VRDRN",Nothing),("VRNGF",Nothing),("VRR",Nothing),("VRWNSN",Nothing),("VS",Nothing),("VSBGP",Just (V2 15725 15129)),("VSGF",Nothing),("VSGKTV",Just (V2 14986 14210)),("VSGR",Just (V2 13404 14519)),("VSKGQ",Nothing),("VT",Just (V2 15727 14733)),("VTBW",Just (V2 15098 13919)),("VTNDC",Nothing),("VTPCNG",Nothing),("VTVTH",Nothing),("VV",Just (V2 14899 14093)),("VVH",Nothing),("VW",Nothing),("VWD",Nothing),("VWFMQ",Nothing),("VWS",Just (V2 12326 13287)),("VWTK",Nothing),("W",Just (V2 15883 14120)),("WB",Just (V2 12337 14389)),("WBC",Nothing),("WBPJN",Just (V2 12993 14902)),("WC",Just (V2 15340 14388)),("WCC",Just (V2 15571 14576)),("WCJGNS",Nothing),("WCNT",Just (V2 12348 13491)),("WCSR",Nothing),("WD",Nothing),("WDCDN",Nothing),("WDH",Just (V2 12999 13939)),("WDQPC",Nothing),("WDWF",Nothing),("WFBJK",Just (V2 12080 14034)),("WFFC",Nothing),("WFFMWK",Just (V2 13211 13301)),("WFGP",Nothing),("WFHGC",Nothing),("WFSGT",Just (V2 11772 13664)),("WGD",Nothing),("WGRM",Nothing),("WGRTF",Nothing),("WHC",Nothing),("WHWM",Just (V2 13057 15387)),("WHWR",Nothing),("WJBPD",Nothing),("WJND",Nothing),("WJPN",Nothing),("WKPGJD",Just (V2 15504 14370)),("WKQHW",Just (V2 13160 15035)),("WMB",Nothing),("WMP",Nothing),("WN",Just (V2 15163 14299)),("WNB",Nothing),("WNHKH",Nothing),("WPBG",Nothing),("WPKP",Just (V2 15821 14184)),("WPNCF",Just (V2 16208 14433)),("WPQBW",Nothing),("WQ",Nothing),("WQF",Nothing),("WQH",Just (V2 15412 13630)),("WQT",Nothing),("WR",Just (V2 15411 14454)),("WRD",Just (V2 12686 14237)),("WRV",Just (V2 12644 14461)),("WS",Just (V2 12968 14092)),("WSC",Just (V2 15627 14656)),("WSCHPV",Nothing),("WTGBV",Nothing),("WTSHQR",Nothing),("WV",Nothing),("WVC",Just (V2 12862 13246)),("WVF",Nothing),("WVH",Just (V2 12677 13767)),("WVHBV",Nothing),("WVJGCH",Nothing),("WVNB",Just (V2 12776 12688)),("WW",Just (V2 11851 14495)),("WWCQ",Nothing),("WWK",Nothing),("WWN",Just (V2 15720 14451)),("X",Nothing)]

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

