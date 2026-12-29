{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Core micro-benchmarks for the exchangealgebra library.
--
-- This is the benchmark harness referenced by the performance roadmap
-- (ROAD_MAP "ベンチマーク基盤の整備"). It measures the algebraic core operations
-- that the Phase 3 optimization work items act on (construction, bar, projection),
-- at a few input sizes so scaling is visible.
--
-- Run:
--   stack bench exchangealgebra-examples:bench-core
--   stack bench exchangealgebra-examples:bench-core \
--     --benchmark-arguments '--output benchmark/result/report.html'
--   stack bench exchangealgebra-examples:bench-core \
--     --benchmark-arguments '--match prefix exact/'
--
-- Existing scalar-producing pipelines end in 'norm' or 'projWithBaseNetNorm'.
-- The @exact/*@ readouts and fixed @exact/gate/*@ readouts force results
-- to normal form. Inputs are constructed inside 'env' so
-- their cost is excluded from the timed region.
--
-- == HatBase key-hashing study (2026-06-08)
--
-- The MoneyDouble re-profile (the former fixed-price-io-spill example) showed HashMap *key hashing* of the
-- @BasePart b@ key — for @HatBase2@ a 4-tuple @(AccountTitles,Company,Company,
-- CountUnit)@ — is the new dominant cost (~33%). The @hash/*@ and @container/*@
-- groups below isolate that cost and compare key representations WITHOUT
-- touching the library, to find the highest-ROI lever before any change:
--
--   * V0 tuple    — baseline (current behavior: 4 chained mixes per key)
--   * V1 packed   — same Eq as the tuple, but Hashable packs to one Word64 (1 mix)
--   * V2 word     — key IS a Word64 (the "intern" ceiling, as a value)
--   * V3 hashed   — 'Data.Hashable.Hashed' (cache the hash in the key)
--   * V4 intmap   — Data.IntMap keyed by the packed Int (no hashing at all)
--   * V5 ordmap   — Data.Map keyed by the tuple (Ord compare instead of hashing)
--
-- Layer A (@hash/*@) measures pure hashing; Layer B (@container/*@) measures the
-- build / lookup / union operations where that hashing actually bites.
module Main (main) where

import           Criterion.Main            hiding (defaultMain)
import           Control.Exception       (evaluate)
import           Control.DeepSeq          (NFData (..), force)
import           Data.Bits                ((.&.), (.|.), shiftL)
import qualified Data.HashMap.Strict      as HM
import           Data.Hashable            (Hashable (..), Hashed, hashed)
import qualified Data.IntMap.Strict       as IM
import           Data.List                (foldl')
import qualified Data.Map.Strict          as M
import qualified Data.Binary              as Binary
import qualified ExchangeAlgebra.Algebra.Transfer as Transfer
import           Data.Word                (Word64)

import qualified Data.Set                 as Set
import qualified Data.Text                as T
import           Data.Time                (Day, addDays, fromGregorian)

import           ExchangeAlgebra.Journal  -- journal constructors and operators
import qualified ExchangeAlgebra.Algebra  as EA
import           ExchangeAlgebra.Algebra.Value (MoneyDecimal, MoneyDouble)
import           ExchangeAlgebra.Accounting.Account
import qualified ExchangeAlgebra.Accounting.Account as Account
import qualified ExchangeAlgebra.Accounting.Exchange as Accounting
import qualified ExchangeAlgebra.Accounting.Closing as Closing
import qualified ExchangeAlgebra.IO.Input as Checked
import qualified ExchangeAlgebra.Journal  as EJ
import qualified ExchangeAlgebra.Accounting.Statements.Metric as Metric
import qualified ExchangeAlgebra.Accounting.TrialBalance.Balance as TrialBalance
import qualified ExchangeAlgebra.IO.Output.Statements     as EW
import qualified ExchangeAlgebra.IO.Output.Csv as Csv
import qualified ExchangeAlgebra.Algebra.Posting as LP
import qualified ExchangeAlgebra.Simulation.Network as Network
import           ElementBench              (elementBenchmarks)
import           SimBench                  (defaultMain, simBenchmarks)
import           System.Directory         (getTemporaryDirectory, removeFile)
import           System.IO                (hClose, openBinaryTempFile)
import           System.Random            (mkStdGen)

-- | Complete benchmark coordinates for owner and two synthetic dimensions.
type LedgerBase = HatBase (Int, Int, Int)

-- | Build two checked postings for one synthetic owner.
-- Invariant: the constant magnitude 1 is accepted by @LP.posted@.
ledgerPosting :: Int -> LP.Posting Double LedgerBase
ledgerPosting owner = LP.entry LP.NotSide amount (owner, 0, 0)
                   <> LP.entry LP.HatSide amount (owner, 0, 1)
  where
    amount = either (error . ("ledgerPosting constant magnitude invariant: " ++) . show)
                    id (LP.posted 1)

-- | Construct a Liner with distinct base keys using non-negative postings.
-- Bulk construction belongs to the fixture, outside the timed region.
largeAlg :: Int -> EA.Alg Double LedgerBase
largeAlg entryCount = EA.unionsMerge
    [ 1 .@ (Not :< (0, 0, i))
    | i <- [1 .. entryCount] ]

-- | Two postings, one at an existing key and one at a new key.
smallAlg :: Int -> EA.Alg Double LedgerBase
smallAlg entryCount =
    (1 .@ (Not :< (0, 0, 1)))
    .+ (1 .@ (Hat :< (0, 0, entryCount + 1)))

-- | Force scalar entries in a merged result without applying bar or compress.
entryCount :: EA.Alg Double LedgerBase -> Int
entryCount = EA.foldEntries (\count value base -> value `seq` base `seq` count + 1) 0

-- | Construct ten scalar entries per owner for repeated algebra unions.
ledgerInitialAlg :: Int -> EA.Alg Double LedgerBase
ledgerInitialAlg owners = EA.unionsMerge
    [ 1 .@ (Not :< (owner, 0, baseNo))
    | owner <- [1 .. owners]
    , baseNo <- [0 .. 9] ]

-- | Cycle through owners with a pair of checked postings per iteration.
ledgerAlgebraPostings :: Int -> [EA.Alg Double LedgerBase]
ledgerAlgebraPostings owners =
    [ LP.postingAlg (ledgerPosting ((i `mod` owners) + 1))
    | i <- [0 .. 9999] ]

-- | Measure repeated algebra union without a journal.
foldLedgerAlgebra :: (EA.Alg Double LedgerBase, [EA.Alg Double LedgerBase])
                  -> EA.Alg Double LedgerBase
foldLedgerAlgebra (initial, postings) = foldl' (.+) initial postings

type A = EA.Alg Double (HatBase AccountTitles)
type J = EJ.Journal Int Double (HatBase AccountTitles)

-- NFData (Journal n v b) comes from the library (ExchangeAlgebra.Journal)
-- since the Simulate.Lite work; no bench-local orphan needed.

-- Rotate over a handful of asset/revenue titles and both Hat/Not sides.
bases4 :: [AccountTitles]
bases4 = [Cash, Deposits, Sales, Products]

mkAlgs :: Int -> [A]
mkAlgs n =
    [ val .@ hb
    | i <- [1 .. n]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4))
    ]

mkJournals :: Int -> [J]
mkJournals n =
    [ (val .@ hb) .| (i `mod` 50)
    | i <- [1 .. n]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4))
    ]

sizes :: [Int]
sizes = [1000, 10000]

------------------------------------------------------------------
-- * Write trial-balance A/B (audit R6: O(a*s) -> non-negative 1-pass)
--
-- The compound / post-closing trial balance previously aggregated each of
-- @a@ distinct account titles by a full @projByAccountTitle@ scan of the
-- @s@-entry algebra (O(a*s)). R6 replaces that with a single 'EA.foldEntries'
-- pass that accumulates per-title gross debit/credit totals (O(s)), then nets
-- each pair. This A/B compares the OLD per-title-scan logic (reproduced
-- locally as 'oldPostClosingRows') against the NEW library path
-- ('EW.postClosingTrialBalanceRows'), on a synthetic ledger with @a = 50@
-- distinct titles and @s = 10000@ entries.

-- 50 distinct account titles (first 50 of the AccountTitles enum).
titles50 :: [AccountTitles]
titles50 = take 50 [toEnum 0 ..]

-- Synthetic ledger: s entries spread across the 50 titles, alternating
-- Hat/Not so each title accrues on both sides (non-trivial netting).
mkTrialAlg :: Int -> A
mkTrialAlg s =
    EA.fromList
      [ val .@ hb
      | i <- [1 .. s]
      , let val = fromIntegral (i `mod` 7 + 1) :: Double
            hb  = (if even i then Hat else Not) :< (titles50 !! (i `mod` 50))
      ]

-- OLD post-closing-trial-balance row builder: the per-title O(a*s) shape that
-- R6 removed (one 'Accounting.projByAccountTitle' filter scan per title). Kept here
-- purely as the benchmark baseline; output matches the library's new rows.
oldPostClosingRows :: A -> [[T.Text]]
oldPostClosingRows alg =
    header : bodyRows ++ [totalRow]
  where
    header = [T.pack "Debit", T.pack "Account Title", T.pack "Credit"]
    titles = filter isReal
           $ Set.toList . Set.fromList
           $ Prelude.map (Accounting.getAccountTitle . EA._hatBase)
           $ EA.toList alg
    isReal t = let d = Account.classifyAccountDivision t
               in d == Account.Assets || d == Account.Liability || d == Account.Equity
    (bodyRows, dT, cT) = foldl' step ([], 0, 0) titles
    step (rows, dt, ct) t =
        let (side, mag) = Accounting.diffRL (Accounting.projByAccountTitle t alg)
            (dCell, cCell) = sideCells (side, mag)
            (dt', ct') = case side of
                Account.Debit  | mag /= 0 -> (dt + mag, ct)
                Account.Credit | mag /= 0 -> (dt, ct + mag)
                _                    -> (dt, ct)
            row = [dCell, tshow t, cCell]
        in (rows ++ [row], dt', ct')
    sideCells (side, mag)
        | mag == 0  = (T.empty, T.empty)
        | otherwise = case side of
            Account.Debit  -> (tshow mag, T.empty)
            Account.Credit -> (T.empty, tshow mag)
            Account.Side   -> (T.empty, T.empty)
    totalRow = [tshow dT, T.pack "Total", tshow cT]

-- | Convert a benchmark value to a text cell.
tshow :: Show a => a -> T.Text
tshow = T.pack . show

-- Force the produced rows to normal form (text cells fully realized).
forceRows :: [[T.Text]] -> Int
forceRows = foldl' (\acc r -> acc + sum (Prelude.map T.length r)) 0

projKey :: [HatBase AccountTitles]
projKey = [Hat :< Cash]

------------------------------------------------------------------
-- * proj multi-concrete A/B (audit R7 perf gate)
--
-- The multi-pattern proj path is taken when the query list has >1 entry. R7
-- proposed, for the all-concrete (no-wildcard) case, replacing the per-query
-- "Map.singleton then Map.unionWith pairUnion" with a direct
-- "Map.lookup + Map.insertWith pairUnion" fold (no throwaway singleton map / no
-- union scan per query). This bench is the A/B gate for that change with @k = 8@
-- concrete query bases over an @N = 4900@-entry algebra (so the multi-pattern
-- fold, not the single-key fast path, is hit). 'norm' forces the projection.
--
-- Gate result (2026-06-11, GHC 9.10.2): the direct-fold variant measured ~57.6us
-- vs ~56.8us baseline — within noise, NOT the required 15% wall reduction. Per
-- the audit plan the patch was discarded and only this bench retained, so the
-- gate can be re-run if the result map / query-list sizes that matter in
-- practice grow enough to make the union-scan removal worthwhile.

-- 8 distinct concrete query bases (4 titles x 2 sides). All concrete, so the
-- all-concrete fast path is taken.
projKeys8 :: [HatBase AccountTitles]
projKeys8 =
    [ s :< t
    | t <- bases4
    , s <- [Hat, Not] ]

-- N entries spread across the same 4 titles / both sides as the queries, so the
-- 8 queries all hit populated bases.
projMultiN :: Int
projMultiN = 4900

mkProjMultiAlg :: Int -> A
mkProjMultiAlg n = EA.fromList
    [ val .@ hb
    | i <- [1 .. n]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4)) ]

------------------------------------------------------------------
-- * Journal append (audit R5 / ROAD_MAP P1b)
--
-- A/B for addJournal/appendMap, which folds rhs postings into an
-- accumulator Journal (the inner loop of Lite's @sigma msgs id@ and of
-- every @<>@ on a ledger). Three scenarios isolate the levers:
--
--   append-base-only  : each rhs journal is a @fromMap@ product (base
--                       non-empty, delta empty). Stresses the
--                       materializeMap/toMap short-circuit (delta null).
--   append-same-note  : all N postings share ONE note key, so every fold
--                       step hits the existing-key branch — the
--                       idempotent axis-index re-insert that P1b removes.
--   append-distinct-note : each posting gets a distinct note key, so every
--                       step is a genuinely new index insert (control).
--
-- Inputs are prebuilt single-posting journals in 'env'; only the fold is
-- timed. 'norm' forces the whole accumulator structure.

appendN :: Int

appendN = 2000

-- One posting per element. 'fromMap' so the rhs is base-only (Lite shape).
mkBaseOnly :: Int -> [J]
mkBaseOnly n =
    [ EJ.fromMap (HM.singleton (i `mod` 50) (val .@ hb))
    | i <- [1 .. n]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4))
    ]

-- All postings share the single note key 0 (existing-key append path).
mkSameNote :: Int -> [J]
mkSameNote n =
    [ (val .@ hb) .| (0 :: Int)
    | i <- [1 .. n]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4))
    ]

-- Each posting gets a distinct note key (new-key append path).
mkDistinctNote :: Int -> [J]
mkDistinctNote n =
    [ (val .@ hb) .| i
    | i <- [1 .. n]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4))
    ]

-- Fold the prebuilt journals with (.+) = addJournal, forcing the result.
foldAppend :: [J] -> Double
foldAppend = norm . foldl' (.+) (mempty :: J)

------------------------------------------------------------------
-- * Quotient decomposition study (dec/*, Phase 1 feat/quotient-decomposition)
--
-- A/B for the dec_κ family: per-key reporting over K company keys, comparing
--   (a) the naive loop — one wildcard balanceBy query per key (K queries),
--   (b) balanceMapBy   — one-pass per-key net (P1c),
--   (c) decBy + norm   — one-pass redundancy-preserving partition,
--   (d) postFromNetBy  — fused classify→net→post.
-- The input alg is prebuilt in 'env' so only the query side is timed.
------------------------------------------------------------------

-- bench-local orphans that make Int a company key
instance Element Int where
    wildcard = -1
instance BaseClass Int where

type CB = HatBase (AccountTitles, Int)
type A2 = EA.Alg Double CB

-- nc companies x 12 postings each (mixed Hat/Not over 4 titles)
mkDecAlg :: Int -> A2
mkDecAlg nc = EA.fromList
    [ val .@ hb
    | c <- [1 .. nc]
    , i <- [1 .. (12 :: Int)]
    , let val = fromIntegral (i `mod` 7 + 1) :: Double
          hb  = (if even i then Hat else Not) :< (bases4 !! (i `mod` 4), c)
    ]

decNs :: [Int]
decNs = [200, 1000]

-- | Force every posting scalar and base as well as the algebra structure.
forceAlgebra :: (HatVal value, NFData value, HatBaseClass base, NFData base)
             => EA.Alg value base -> ()
forceAlgebra = EA.foldEntries (\result value postingBase ->
    rnf value `seq` rnf postingBase `seq` result) ()

------------------------------------------------------------------
-- * EA 0.6 readout gate: fixed 0.5.x workloads
------------------------------------------------------------------

-- | One coordinate per synthetic owner and a fixed account-title cycle.
type GateBase = HatBase (AccountTitles, T.Text)
type GateAlg = EA.Alg Double GateBase
type GateJournal = EJ.Journal Int Double GateBase

-- | Cycle through four concrete titles without a partial list lookup.
gateTitle :: Int -> AccountTitles
gateTitle owner = case owner `mod` 4 of
    0 -> Cash
    1 -> Deposits
    2 -> Sales
    _ -> Products

-- | Alternate the structural posting side.
gateSide :: Int -> Hat
gateSide posting
    | even posting = Hat
    | otherwise = Not

-- | Scale an integer magnitude into the requested value series.
gateMagnitude :: Bool -> Int -> Double
gateMagnitude decimal units
    | decimal = fromIntegral units / 100
    | otherwise = fromIntegral units

-- | Construct non-negative integer or two-decimal postings in a stable order.
-- Invariant: each magnitude is finite and within the checked accumulator range.
gateEntries :: Bool -> Int -> Int -> [(Double, GateBase)]
gateEntries decimal baseCount entriesPerBase =
    [ (magnitude, side :< (title, T.pack (show owner)))
    | owner <- [1 .. baseCount]
    , posting <- [1 .. entriesPerBase]
    , let title = gateTitle owner
          side = gateSide posting
          units = 1 + ((owner * 17 + posting * 13) `mod` 97)
          magnitude = gateMagnitude decimal units
    ]

-- | Build the algebra before timing any readout.
gateAlg :: Bool -> Int -> Int -> GateAlg
gateAlg decimal baseCount entriesPerBase = EA.fromList
    [ magnitude .@ postingBase
    | (magnitude, postingBase) <- gateEntries decimal baseCount entriesPerBase
    ]

-- | Build a short row of equal and opposite pairs before timing bar.
shortBarInput :: Int -> IO GateAlg
shortBarInput n = evaluate (forceAlgebra row `seq` row)
  where
    row = foldl' (.+) mempty
        [ fromIntegral i .@ h :< (gateTitle i, T.pack (show i))
        | i <- [1 .. n `div` 2], h <- [Not, Hat] ]

-- | Queries on a short row: one known base, one account title, and both at once.
shortQueries :: [(String, [GateBase])]
shortQueries =
    [ ("concrete", [exact])
    , ("title", [title])
    , ("overlapping", [exact, title])
    ]
  where
    exact = Not :< (Deposits, T.pack "1")
    title = HatNot :< (Deposits, T.empty)

-- | Build the same postings with deterministic note identifiers.
gateJournal :: Int -> Int -> GateJournal
gateJournal baseCount entriesPerBase = EJ.fromList
    [ (magnitude .@ postingBase) .| (index `mod` 32)
    | (index, (magnitude, postingBase)) <- zip [0 ..] (gateEntries False baseCount entriesPerBase)
    ]

-- | Force the entire algebra, including posting scalars, in Criterion's env.
preparedAlg :: Bool -> Int -> Int -> IO GateAlg
preparedAlg decimal baseCount entriesPerBase = do
    let algebra = gateAlg decimal baseCount entriesPerBase
    evaluate (forceAlgebra algebra `seq` algebra)

-- | Force the journal and all of its posting scalars outside the timed action.
preparedJournal :: Int -> Int -> IO GateJournal
preparedJournal baseCount entriesPerBase = do
    let journal = gateJournal baseCount entriesPerBase
    evaluate (forceAlgebra (EJ.toAlg journal) `seq` journal)

-- | Build balanced checked entries with one distinct note per synthetic base.
gateCheckedEntries :: Int -> Int -> [(Int, [(Side, AccountTitles, Double)])]
gateCheckedEntries baseCount entriesPerBase =
    [ (owner, concat
        [ [(Debit, Cash, magnitude), (Credit, Sales, magnitude)]
        | posting <- [1 .. entriesPerBase `div` 2]
        , let magnitude = fromIntegral (1 + ((owner * 17 + posting * 13) `mod` 97))
        ])
    | owner <- [1 .. baseCount]
    ]

-- | Force the accepted checked journal and reject a broken fixture.
-- Invariant: each generated entry has matching debit and credit postings.
forceCheckedJournal :: Either errorType (EJ.Journal Int Double (HatBase AccountTitles)) -> ()
forceCheckedJournal (Left _) = error "gateCheckedEntries balance invariant"
forceCheckedJournal (Right journal) = forceAlgebra (EJ.toAlg journal)

-- | Force the period-result magnitude without formatting its successful result.
-- Invariant: finite, concrete fixture entries yield a valid period result.
forcePeriodResult :: Either Metric.MetricError (Metric.PeriodResult Double) -> ()
forcePeriodResult (Left failure) = error ("period-result fixture invariant: " ++ show failure)
forcePeriodResult (Right Metric.PeriodBreakEven) = ()
forcePeriodResult (Right (Metric.PeriodProfit value)) = rnf value
forcePeriodResult (Right (Metric.PeriodLoss value)) = rnf value

-- | Force account-balance scalars without a bench-local NFData instance.
forceAccountBalances :: M.Map AccountTitles (TrialBalance.AccountBalance Double) -> ()
forceAccountBalances = M.foldl' (\result accountBalance ->
    result `seq` case accountBalance of
        TrialBalance.NoBalance -> ()
        TrialBalance.DebitBalance value -> rnf value
        TrialBalance.CreditBalance value -> rnf value) ()

-- | Force closing entries and reject a broken finite input fixture.
-- Invariant: the fixed non-negative posting values stay within Double's range.
forceClosingEntries :: Show e => Either e GateAlg -> ()
forceClosingEntries (Left failure) = error ("closing-entries fixture invariant: " ++ show failure)
forceClosingEntries (Right algebra) = forceAlgebra algebra

-- | Recover the synthetic owner key for per-base aggregation.
gateOwner :: (AccountTitles, T.Text) -> Maybe T.Text
gateOwner (_, owner) = Just owner

-- | Select all populated bases on the Not side.
gateNotQuery :: GateBase
gateNotQuery = Not :< (AccountTitle, T.empty)

-- | Select all populated bases on the Hat side.
gateHatQuery :: GateBase
gateHatQuery = Hat :< (AccountTitle, T.empty)

-- | Select all populated coordinates on either side of the algebra.
gateAllQuery :: GateBase
gateAllQuery = HatNot :< (AccountTitle, T.empty)

-- | Select every note represented in the fixed journal fixture.
gateNotes :: [Int]
gateNotes = [0 .. 31]

-- | Preserve the key while posting a non-negative net magnitude.
gatePost :: T.Text -> Double -> GateAlg
gatePost owner value = value .@ (Not :< (Cash, owner))

-- | Run the six shared algebra readouts.
gateShared :: String -> Bool -> [Benchmark]
gateShared family decimal =
    [ env (preparedAlg decimal baseCount entriesPerBase) $ \algebra ->
        bgroup ("exact/gate/" ++ family ++ "/" ++ function ++ "/K=" ++ show baseCount
              ++ "/n=" ++ show entriesPerBase) (measure algebra)
    | (function, measure) <- operations
    , baseCount <- [200, 1000]
    , entriesPerBase <- [10, 100]
    ]
  where
    operations =
        [ ("bar", \a ->
            [ bench "normal" $ nf (forceAlgebra . bar) a ])
        , ("norm", \a ->
            [ bench "normal" $ nf norm a ])
        , ("balance", \a ->
            [ bench "normal" $ nf Accounting.balance a ])
        , ("diffRL", \a ->
            [ bench "normal" $ nf Accounting.diffRL a ])
        , ("balanceMapBy", \a ->
            [ bench "normal" $ nf (EA.balanceMapBy gateOwner) a ])
        , ("netPairMapBy", \a ->
            [ bench "normal" $ nf (EA.netPairMapBy gateOwner) a ])
        ]

-- | Use the readout gate's terms, distributed round-robin over the notes.
shapeBook :: Int -> Int -> (Int -> Bool) -> GateJournal
shapeBook count bases packed = EJ.fromMap (HM.mapWithKey assemble notes)
  where
    notes = HM.fromListWith (++)
        [(i `mod` count, [v .@ b]) | (i,(v,b)) <- zip [0..] (gateEntries False bases 10)]
    assemble i xs
        | packed i = EA.sigma (reverse xs) id
        | otherwise = EA.fromList (reverse xs)

-- | Keep the number of terms fixed while changing the number of distinct bases.
smallNotes :: Int -> ([GateAlg] -> GateAlg) -> GateJournal
smallNotes count assemble = EJ.fromList
    [ assemble [term (1 + (4*n+i) `mod` count) (gateSide i) | i <- [0..3]] .| n
    | n <- [0..999] ]
  where
    term k h = fromIntegral k .@ h :< (gateTitle k, T.pack (show k))

-- | Each small map has two terms on a single base in the large map.
unevenNotes :: GateJournal
unevenNotes = EJ.fromList $
    (EA.fromList [1 .@ key i | i <- [1..10000]] .| 0) :
    [EA.fromList [1 .@ key i, 2 .@ key i] .| i | i <- [1..1000]]
  where
    key i = Not :< (gateTitle i, T.pack (show i))

-- | Change only the value type of the integer gate.
moneyNotes :: (HatVal v, Num v) => EJ.Journal Int v GateBase
moneyNotes = EJ.fromList
    [(fromInteger (round v) .@ b) .| (i `mod` 32)
    | (i,(v,b)) <- zip [0..] (gateEntries False 200 10)]

-- | Force every input term before measuring settlement and traversal.
journalShapes :: Benchmark
journalShapes = bgroup "Journal.bar/shape"
    [ measure "large" (shapeBook 32 10000 (const False))
    , measure "short" (smallNotes 200 (foldl' (.+) mempty))
    , measure "tiny-maps-K200" (smallNotes 200 EA.fromList)
    , measure "tiny-maps-K4000" (smallNotes 4000 EA.fromList)
    , measure "columns" (shapeBook 32 1000 (const True))
    , measure "mixed" (shapeBook 32 1000 even)
    , measure "one-note" (shapeBook 1 1000 (const False))
    , measure "two-notes" (shapeBook 2 1000 (const False))
    , measure "big-and-tiny" unevenNotes
    , measure "money-double" (moneyNotes :: EJ.Journal Int MoneyDouble GateBase)
    , measure "money-decimal" (moneyNotes :: EJ.Journal Int MoneyDecimal GateBase)
    , env (prepare (bar (gateJournal 1000 10))) $ \book ->
        bench "query" $ nf (\j -> [EJ.projWithBaseNetNorm [q] j | q <- queries]) book
    ]
  where
    prepare :: (HatVal v, NFData v) => EJ.Journal Int v GateBase -> IO (EJ.Journal Int v GateBase)
    prepare j = evaluate (forceAlgebra (EJ.toAlg j) `seq` j)
    measure :: (HatVal v, NFData v) => String -> EJ.Journal Int v GateBase -> Benchmark
    measure name input = env (prepare input) $ \book ->
        bench name $ nf (forceAlgebra . EJ.toAlg . bar) book
    queries = [HatNot :< (AccountTitle, T.pack (show i)) | i <- [1..20 :: Int]]

-- | Run integer-only algebra and journal readouts at the same four sizes.
gateInteger :: [Benchmark]
gateInteger =
    [journalShapes] ++
    [ env (preparedAlg False baseCount entriesPerBase) $ \algebra ->
        bgroup ("exact/gate/I/" ++ function ++ "/K=" ++ show baseCount
              ++ "/n=" ++ show entriesPerBase) (measure algebra)
    | (function, measure) <- algebraOperations
    , baseCount <- [200, 1000]
    , entriesPerBase <- [10, 100]
    ] ++
    [ env (evaluate (force (gateCheckedEntries baseCount entriesPerBase))) $ \entries ->
        bgroup ("gate-ref/checked-acceptance/checkedJournal/K=" ++ show baseCount
              ++ "/n=" ++ show entriesPerBase)
            [ bench "normal" $ nf (forceCheckedJournal . Checked.checkedJournal) entries ]
    | baseCount <- [200, 1000]
    , entriesPerBase <- [10, 100]
    ] ++
    [ env (preparedJournal baseCount entriesPerBase) $ \journal ->
        bgroup ("exact/gate/I/" ++ function ++ "/K=" ++ show baseCount
              ++ "/n=" ++ show entriesPerBase) (measure journal)
    | (function, measure) <- journalOperations
    , baseCount <- [200, 1000]
    , entriesPerBase <- [10, 100]
    ]
  where
    algebraOperations =
        [ ("Alg.compress", \a -> [bench "normal" $ nf (forceAlgebra . compress) a])
        , ("postFromNetBy", \a ->
            [ bench "normal" $ nf (forceAlgebra . EA.postFromNetBy
                (\postingBase -> case postingBase of
                    _ :< (_, owner) -> Just owner) gatePost) a ])
        , ("projNetNorm", \a ->
            [ bench "normal" $ nf (EA.projNetNorm [gateAllQuery]) a ])
        , ("balanceBy", \a ->
            [ bench "normal" $ nf (EA.balanceBy [gateNotQuery] [gateHatQuery]) a ])
        , ("closingEntries", \a ->
            [ bench "normal" $ nf (forceClosingEntries . Closing.closingEntries) a ])
        , ("accountBalances", \a ->
            [ bench "normal" $ nf (forceAccountBalances . TrialBalance.accountBalances) a ])
        , ("periodResultOfAlg", \a ->
            [ bench "normal" $ nf (forcePeriodResult . Metric.periodResultOfAlg) a ])
        ]
    journalOperations =
        [ ("Journal.bar", \j ->
            [ bench "normal" $ nf (forceAlgebra . EJ.toAlg . bar) j ])
        , ("Journal.compress", \j ->
            [ bench "normal" $ nf (forceAlgebra . EJ.toAlg . compress) j ])
        , ("projWithBaseNetNorm", \j ->
            [ bench "normal" $ nf (EJ.projWithBaseNetNorm [gateAllQuery]) j ])
        , ("projWithNoteBaseNetNorm", \j ->
            [ bench "normal" $ nf (EJ.projWithNoteBaseNetNorm gateNotes [gateAllQuery]) j ])
        ]

-- | Keep numerical stress cases outside the performance acceptance gate.
referenceGate :: [Benchmark]
referenceGate =
    [ env (evaluate (forceAlgebra algebra `seq` algebra)) $ \prepared ->
        bgroup ("exact/stress/" ++ series ++ "/norm")
            [ bench "normal" $ nf norm prepared ]
    | (series, algebra) <- referenceCases
    ] ++
    [ env (evaluate (forceAlgebra algebra `seq` algebra)) $ \prepared ->
        bgroup ("exact/stress/" ++ series ++ "/bar")
            [ bench "normal" $ nf (forceAlgebra . bar) prepared ]
    | (series, algebra) <- referenceCases
    ]
  where
    referenceCases =
        [ ("exponent-gap", referenceAlg [1e100, 1e-100, 1e-80])
        , ("cancellation", referenceAlg [1e16, 1, 1e16, 1])
        , ("subnormal", referenceAlg (replicate 10 (encodeFloat 1 (-1074))))
        , ("many-bases-K=10000", gateAlg False 10000 10)
        ]
    referenceAlg values = EA.fromList
        [ value .@ (side :< (Cash, T.pack "1"))
        | (index, value) <- zip [(0 :: Int) ..] values
        , let side = gateSide (index + 1)
        ]

------------------------------------------------------------------
-- * HatBase key-hashing study
------------------------------------------------------------------

-- | The real Alg HashMap key for @HatBase2@: @BasePart (HatBase a) = a@, here the
-- 4-tuple. AccountTitles/CountUnit hash via @fromEnum@; Company is an Int with
-- wildcard @-1@. The tuple Hashable chains a mix per component (4 mixes/key).
type Key4 = (AccountTitles, Int, Int, CountUnit)

-- | V1: identical Eq to the tuple, but the hash packs the 4 axes into one Word64
-- and mixes once. Measures "make the hash cheaper, same key type" (lever L1).
newtype PK = PK Key4 deriving (Eq)
instance NFData PK where rnf (PK k) = rnf k
instance Hashable PK where
    {-# INLINE hashWithSalt #-}
    hashWithSalt s (PK k) = hashWithSalt s (packKey k)

-- | V2: the key *is* a Word64 (the interning ceiling, as a value — lever L3 upper
-- bound without the merge-time id reconciliation machinery).
newtype KW = KW Word64 deriving (Eq, NFData, Hashable)

-- | Pack @(account, company1, company2, unit)@ into a Word64 and mix once.
-- Injective for the representable ranges (account/unit < 256, company in
-- [-1, 2^24-2]); out-of-range only collides (HashMap falls back to Eq), it is
-- never incorrect. The @+1@ offset makes the wildcard company @-1@ encode as 0,
-- so no negative shows up in the field.
packKey :: Key4 -> Word64
packKey (a, c1, c2, u) =
        (fromIntegral (fromEnum a) .&. 0xFF)
    .|. ((fromIntegral (fromEnum u) .&. 0xFF) `shiftL` 8)
    .|. (encComp c1 `shiftL` 16)
    .|. (encComp c2 `shiftL` 40)
  where
    encComp :: Int -> Word64
    encComp x = fromIntegral (x + 1) .&. 0xFFFFFF
{-# INLINE packKey #-}

-- | @m@ companies → @m*m@ distinct keys, mirroring the all-pairs trade network.
mkKeys :: Int -> [Key4]
mkKeys m =
    [ (acct, c1, c2, unit)
    | c1 <- [1 .. m]
    , c2 <- [1 .. m]
    , let acct = bases4 !! ((c1 + c2) `mod` 4)
          unit = if even (c1 * c2) then Amount else Yen
    ]

-- Container builders (one per key representation). insertWith (+) so colliding
-- keys combine, exactly like the Pair-merge in the real Liner.
buildHM :: [Key4] -> HM.HashMap Key4 Double
buildHM = foldl' (\m k -> HM.insertWith (+) k 1 m) HM.empty

buildPK :: [Key4] -> HM.HashMap PK Double
buildPK = foldl' (\m k -> HM.insertWith (+) (PK k) 1 m) HM.empty

buildKW :: [Key4] -> HM.HashMap KW Double
buildKW = foldl' (\m k -> HM.insertWith (+) (KW (packKey k)) 1 m) HM.empty

buildHashed :: [Key4] -> HM.HashMap (Hashed Key4) Double
buildHashed = foldl' (\m k -> HM.insertWith (+) (hashed k) 1 m) HM.empty

buildIM :: [Key4] -> IM.IntMap Double
buildIM = foldl' (\m k -> IM.insertWith (+) (fromIntegral (packKey k)) 1 m) IM.empty

buildM :: [Key4] -> M.Map Key4 Double
buildM = foldl' (\m k -> M.insertWith (+) k 1 m) M.empty

-- Pure hashing fold (Layer A): hash every key, sum the salts.
hashFold :: Hashable a => [a] -> Int
hashFold = foldl' (\acc k -> acc + hashWithSalt 0 k) 0
{-# INLINE hashFold #-}

-- Companies per size: m → m*m keys. 40²=1600, 120²=14400 distinct bases.
hashMs :: [Int]
hashMs = [40, 120]

label :: Int -> String
label m = "N=" ++ show (m * m)

-- | One or twenty ordered postings per base, with both sides in the latter shape.
pairFixture :: Int -> EA.Alg Double LedgerBase
pairFixture perBase = EA.unionsMerge
    [ fromIntegral j .@ (side (i + j) :< (0, 0, i))
    | i <- [1 .. 1000]
    , j <- [1 .. perBase] ]
  where
    side :: Int -> Hat
    side j | odd j = Hat
           | otherwise = Not

-- | Fully traverse the fixture before timing; Alg's NFData is intentionally shallow.
preparePairFixture :: Int -> IO (EA.Alg Double LedgerBase)
preparePairFixture perBase = do
    let algebra = pairFixture perBase
    _ <- evaluate (entryCount algebra)
    pure algebra

-- | Relabel three disjoint source bases through the generic transfer API.
pairTransfer :: EA.Alg Double LedgerBase -> Int
pairTransfer algebra = case pairRules of
    Left problem -> error (show problem)
    Right rules -> case Transfer.transferEntries rules algebra of
        Left problem -> error (show problem)
        Right result -> entryCount result
  where
    pairRules :: Either (Transfer.TransferRuleError Double LedgerBase)
                        (Transfer.TransferRules Double LedgerBase)
    pairRules = Transfer.mkTransferRules
        [ Transfer.TransferRule (HatNot :< (0, 0, i))
            (HatNot :< (0, 1, i)) Transfer.Relabel
        | i <- [1 .. 3] ]

-- | Per-operation costs for compact and redundant pair shapes.
pairBenchmarks :: [Benchmark]
pairBenchmarks =
    [ env (preparePairFixture perBase) $ \algebra ->
        bgroup ("Pair/" ++ name)
            [ bench "filter" $ nf (entryCount . EA.filter (isHat . EA._hatBase)) algebra
            , bench "proj-concrete" $ nf
                (entryCount . EA.proj [HatNot :< (0, 0, 1)]) algebra
            , bench "proj-wildcard" $ nf
                (entryCount . EA.proj [HatNot :< (0, 0, wildcard)]) algebra
            , bench "transferEntries" $ nf pairTransfer algebra
            , bench "mapPosting" $ nf
                (entryCount . EA.mapPosting (\v b -> (v * 2, b))) algebra
            , env (evaluate (force (EA.toList algebra))) $ \postings ->
                bench "append-sequential" $ nf
                    (entryCount . foldl' (.+) EA.Zero) postings
            , bench "toList" $ nf (sum . fmap EA._val . EA.toList) algebra
            , bench "foldEntries" $ nf (EA.foldEntries (\n v _ -> n + v) 0) algebra
            , bench "encode" $ nf Binary.encode algebra
            , env (evaluate (force (Binary.encode algebra))) $ \bytes ->
                bench "decode" $ nf (entryCount . Binary.decode) bytes
            ]
    | (name, perBase) <- [("singleton", 1), ("redundant-20", 20)] ]

-- | Date-bearing bases for the journal and account ledger readouts.
-- Obtain the base dictionary from EA's ExBaseClass instance. Resolving Hashable Day
-- directly here would also see the instance from Criterion's time-compat dependency.
type CsvBase = HatBase (AccountTitles, Wild Day)

-- | Cycle through 20 titles and 97 positive amounts over consecutive dates.
-- Invariant: The benchmark sizes and day counts are positive.
csvLedger :: Accounting.ExBaseClass CsvBase => Int -> Int -> EA.Alg Double CsvBase
csvLedger size dayCount = EA.fromList
    [ magnitude .@ (direction :< (title, Exactly date))
    | i <- [0 .. size - 1]
    , let magnitude = fromIntegral (i `mod` 97 + 1)
          title     = toEnum (i `mod` 20)
          direction
              | i `mod` 7 == 0 = Hat
              | otherwise      = Not
          date      = addDays (fromIntegral (i * dayCount `div` size)) (fromGregorian 2026 1 1)
    ]

-- | The fixture stores a concrete date on every term.
csvDay :: CsvBase -> Day
csvDay (_ :< (_, Exactly day)) = day
csvDay (_ :< (_, Wild))        = error "csvLedger requires concrete dates"

-- | Force every value and base before timing a readout.
prepareCsvLedger :: Accounting.ExBaseClass CsvBase => Int -> Int -> IO (EA.Alg Double CsvBase)
prepareCsvLedger size dayCount = do
    let algebra = csvLedger size dayCount
    evaluate (forceAlgebra algebra)
    pure algebra

-- | Allocate a private output file for the writer and remove it after the benchmark.
csvWriter :: Accounting.ExBaseClass CsvBase
          => String
          -> Int
          -> Int
          -> (FilePath -> EA.Alg Double CsvBase -> IO ())
          -> Benchmark
csvWriter name size dayCount write =
    env (prepareCsvLedger size dayCount) $ \algebra ->
        envWithCleanup temporaryFile removeFile $ \path ->
            bench name $ nfAppIO (write path) algebra
  where
    temporaryFile :: IO FilePath
    temporaryFile = do
        directory      <- getTemporaryDirectory
        (path, handle) <- openBinaryTempFile directory "exchangealgebra-bench.csv"
        hClose handle
        pure path

-- | Measure row construction separately from the complete CSV writes.
ioBenchmarks :: Accounting.ExBaseClass CsvBase => Benchmark
ioBenchmarks = bgroup "IO"
    [ bgroup "writeJournal"
        [ csvWriter ("s=" ++ show size ++ "/d=" ++ show dayCount) size dayCount writeJournal
        | (size, dayCount) <- [(20, 2), (1000, 25), (10000, 250), (10000, 1), (40000, 1000)]
        ]
    , env (prepareCsvLedger 10000 250) $ \algebra ->
        bench "journalRows/s=10000/d=250" $ nf (\a -> EW.journalRows a csvDay) algebra
    , csvWriter "writeAccountOf/s=10000/d=250" 10000 250 writeAccounts
    , bgroup "csvTranspose"
        [ transposeBench "5x10000" (replicate 5 10000)
        , transposeBench "5000x5"  (replicate 5000 5)
        , transposeBench "300x300" (replicate 300 300)
        , transposeBench "300xragged" [0 .. 299]
        ]
    ]
  where
    writeJournal :: FilePath -> EA.Alg Double CsvBase -> IO ()
    writeJournal path algebra = EW.writeJournal path algebra csvDay

    writeAccounts :: FilePath -> EA.Alg Double CsvBase -> IO ()
    writeAccounts path algebra = EW.writeAccountOf Account.concreteAccountTitles path algebra csvDay

    transposeBench :: String -> [Int] -> Benchmark
    transposeBench name lengths =
        env (pure [replicate width "cell" | width <- lengths]) $ \matrix ->
            bench name $ nf Csv.csvTranspose matrix

main :: IO ()
main = defaultMain $ gateShared "I" False ++ gateShared "D2" True ++ gateInteger
    ++ referenceGate ++ pairBenchmarks ++ elementBenchmarks ++ simBenchmarks ++
    -- The large operand is a Liner. The small operand hits one existing and
    -- one new base key. All inputs are forced before each timed operation.
    [ ioBenchmarks
    , bgroup "Alg/big-plus-small"
        [ env (evaluate (force (largeAlg size, smallAlg size))) $ \inputs ->
            let (big, small) = inputs in
            bgroup ("N=" ++ show size)
                [ bench "whnf" $ whnf (uncurry (.+)) inputs
                , bench "nf" $ nf (uncurry (.+)) inputs
                , bench "entries" $ nf (entryCount . uncurry (.+)) inputs
                , env (evaluate (big .+ small)) $ \merged ->
                    bench "force-only" $ nf id merged
                ]
        | size <- [1000, 100000] ]
    -- The previous samplers did not finish in practical time at 100,000 nodes.
    , bgroup "Network/kRegular"
        [ bench (show n) $ nf (\size -> Network.kRegular (mkStdGen 0) [1 .. size] 10) n
        | n <- [10000, 100000 :: Int] ]
    , bgroup "Network/scaleFree"
        [ bench (show n) $ nf (\size -> Network.scaleFree (mkStdGen 0) [1 .. size] 3) n
        | n <- [10000, 100000 :: Int] ]
    , bgroup "Journal/big-plus-small-same-note"
        [ env (evaluate (force (largeAlg size .| (0 :: Int),
                                smallAlg size .| (0 :: Int)))) $ \inputs ->
            let (big, small) = inputs in
            bgroup ("N=" ++ show size)
                [ bench "whnf" $ whnf (uncurry (<>)) inputs
                , bench "nf" $ nf (uncurry (<>)) inputs
                , env (evaluate (big <> small)) $ \merged ->
                    bench "force-only" $ nf id merged
                ]
        | size <- [1000, 100000] ]
    , bgroup "Alg/amortized-k10000"
        [ env (evaluate (force (ledgerInitialAlg owners,
                                ledgerAlgebraPostings owners))) $ \inputs ->
            bgroup ("A=" ++ show owners)
                [ bench "whnf" $ whnf foldLedgerAlgebra inputs
                , bench "nf" $ nf foldLedgerAlgebra inputs
                , env (evaluate (foldLedgerAlgebra inputs)) $ \merged ->
                    bench "force-only" $ nf id merged
                ]
        | owners <- [100, 1000, 10000] ]
    , bgroup "Alg/fromList"
        [ env (pure (mkAlgs n)) $ \xs ->
            bench (show n) $ whnf (norm . EA.fromList) xs
        | n <- sizes ]
    , bgroup "Alg/sigma"
        [ env (pure (mkAlgs n)) $ \xs ->
            bench (show n) $ whnf (\ys -> norm (EA.sigma ys id)) xs
        | n <- sizes ]
    , bgroup "Alg/unionsMerge"
        [ env (pure (mkAlgs n)) $ \xs ->
            bench (show n) $ whnf (norm . EA.unionsMerge) xs
        | n <- sizes ]
    , bgroup "Alg/bar"
        [ env (pure (mkAlgs n)) $ \xs ->
            bench (show n) $ whnf (norm . bar . EA.fromList) xs
        | n <- sizes ]
    , bgroup "Alg/bar/short"
        [ env (shortBarInput n) $ \a ->
            bench (show n) $ nf (forceAlgebra . EA.bar) a
        | n <- [2, 8] ]
    , bgroup "Alg/projNetNorm/short"
        [ env (shortBarInput n) $ \a -> bgroup (show n)
            [ bench name $ nf (EA.projNetNorm queries) a
            | (name, queries) <- shortQueries ]
        | n <- [2, 8] ]
    , bgroup "Alg/proj"
        [ env (pure (mkAlgs n)) $ \xs ->
            bench (show n) $ whnf (norm . EA.proj projKey . EA.fromList) xs
        | n <- sizes ]
    -- Keep the input terms in env. Construct the algebra inside the timed function
    -- so each iteration builds its own lazy wildcard index.
    , bgroup "Alg/wildcard-index-build"
        [ env (pure terms) $ \inputs ->
            bench (show n) $ nf
                (EA.projNetNorm [Not :< (1, (.#), 0)]
                    . EA.fromList
                    . Prelude.map (uncurry (.@)))
                inputs
        | n <- [10000, 100000]
        , let terms :: [(Double, LedgerBase)]
              terms =
                  [ (1, Not :< (i `div` 2, i `mod` 2, 0))
                  | i <- [0 .. n - 1]
                  ]
        ]
    -- audit R7: all-concrete multi-pattern proj (k=8 concrete bases, N=4900).
    -- Algebra prebuilt in env so only the projection (the multi-pattern fold) is
    -- timed.
    , bgroup "proj/multi-concrete"
        [ env (pure (mkProjMultiAlg projMultiN)) $ \alg ->
            bench ("k=8,N=" ++ show projMultiN) $ whnf (norm . EA.proj projKeys8) alg ]
    -- fromList is a strict left fold (L.foldl' (.+) mempty); ~15x at N=10000,
    -- wider at larger N (the old lazy right fold was super-linear to force).
    , bgroup "Journal/fromList+projWithBaseNetNorm"
        [ env (pure (mkJournals n)) $ \js ->
            bench (show n) $ whnf (EJ.projWithBaseNetNorm projKey . EJ.fromList) js
        | n <- sizes ]

    ------------------------------------------------------------------
    -- Journal append (audit R5 / ROAD_MAP P1b)
    ------------------------------------------------------------------
    , bgroup "Journal/append-base-only"
        [ env (pure (mkBaseOnly appendN)) $ \js ->
            bench (show appendN) $ whnf foldAppend js ]
    , bgroup "Journal/append-same-note"
        [ env (pure (mkSameNote appendN)) $ \js ->
            bench (show appendN) $ whnf foldAppend js ]
    , bgroup "Journal/append-distinct-note"
        [ env (pure (mkDistinctNote appendN)) $ \js ->
            bench (show appendN) $ whnf foldAppend js ]

    ------------------------------------------------------------------
    -- Write trial-balance A/B (audit R6: O(a*s) -> 1-pass O(s))
    -- a = 50 distinct titles, s = 10000 entries.
    ------------------------------------------------------------------
    , bgroup "Write/trialBalance-old-O(a*s)"
        [ env (pure (mkTrialAlg 10000)) $ \alg ->
            bench "a=50,s=10000" $ whnf (forceRows . oldPostClosingRows) alg ]
    , bgroup "Write/trialBalance-new-1pass"
        [ env (pure (mkTrialAlg 10000)) $ \alg ->
            bench "a=50,s=10000" $ whnf (forceRows . EW.postClosingTrialBalanceRows) alg ]

    ------------------------------------------------------------------
    -- Quotient decomposition study (dec/*)
    ------------------------------------------------------------------
    , bgroup "dec/naive-balanceBy-per-key"
        [ env (pure (mkDecAlg nc)) $ \x ->
            bench ("K=" ++ show nc) $ whnf
                (\a -> foldl'
                    (\acc c -> acc + EA.balanceBy [Not :< ((.#), c)] [Hat :< ((.#), c)] a)
                    0 [1 .. nc])
                x
        | nc <- decNs ]
    , bgroup "dec/balanceMapBy"
        [ env (pure (mkDecAlg nc)) $ \x ->
            bench ("K=" ++ show nc) $ whnf
                (\a -> M.foldl' (+) 0 (EA.balanceMapBy (\(_, c) -> Just c) a))
                x
        | nc <- decNs ]
    , bgroup "dec/decBy+norm"
        [ env (pure (mkDecAlg nc)) $ \x ->
            bench ("K=" ++ show nc) $ whnf
                (\a -> M.foldl' (\acc al -> acc + norm al) 0
                           (EA.decBy (\(_ :< (_, c)) -> Just c) a))
                x
        | nc <- decNs ]
    , bgroup "dec/postFromNetBy"
        [ env (pure (mkDecAlg nc)) $ \x ->
            bench ("K=" ++ show nc) $ whnf
                (\a -> norm (EA.postFromNetBy
                    (\b -> case b of (Hat :< (t, c)) -> Just (t, c); _ -> Nothing)
                    (\(t, c) v -> v .@ (Not :< (t, c)))
                    a))
                x
        | nc <- decNs ]

    ------------------------------------------------------------------
    -- Exact readouts through the ordinary API
    ------------------------------------------------------------------
    , bgroup "exact/norm"
        [ env (pure (mkDecAlg nc)) $ \algebra -> bgroup ("K=" ++ show nc)
            [ bench "norm" $ whnf (rnf . norm) algebra ]
        | nc <- decNs ]
    , bgroup "exact/bar"
        [ env (pure (mkDecAlg nc)) $ \algebra -> bgroup ("K=" ++ show nc)
            [ bench "bar" $ whnf (forceAlgebra . bar) algebra ]
        | nc <- decNs ]
    , bgroup "exact/balanceMapBy"
        [ env (pure (mkDecAlg nc)) $ \algebra -> bgroup ("K=" ++ show nc)
            [ bench "balanceMapBy" $
                whnf (rnf . EA.balanceMapBy (\(_, company) -> Just company)) algebra ]
        | nc <- decNs ]
    , bgroup "exact/netPairMapBy"
        [ env (pure (mkDecAlg nc)) $ \algebra -> bgroup ("K=" ++ show nc)
            [ bench "netPairMapBy" $
                whnf (rnf . EA.netPairMapBy (\(_, company) -> Just company)) algebra ]
        | nc <- decNs ]

    ------------------------------------------------------------------
    -- Layer A: pure key hashing (HatBase key-hashing study)
    ------------------------------------------------------------------
    , bgroup "hash/tuple"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ whnf hashFold ks
        | m <- hashMs ]
    , bgroup "hash/packed"
        [ env (pure (fmap PK (mkKeys m))) $ \ks -> bench (label m) $ whnf hashFold ks
        | m <- hashMs ]
    , bgroup "hash/word"
        [ env (pure (fmap (KW . packKey) (mkKeys m))) $ \ks -> bench (label m) $ whnf hashFold ks
        | m <- hashMs ]
    , bgroup "hash/hashed"
        [ env (pure (fmap hashed (mkKeys m))) $ \ks -> bench (label m) $ whnf hashFold ks
        | m <- hashMs ]
    , bgroup "hash/int"
        [ env (pure (fmap (fromIntegral . packKey) (mkKeys m) :: [Int])) $ \ks ->
            bench (label m) $ whnf hashFold ks
        | m <- hashMs ]

    ------------------------------------------------------------------
    -- Layer B1: container build (insertWith over all keys)
    ------------------------------------------------------------------
    , bgroup "container-build/tuple"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ nf buildHM ks | m <- hashMs ]
    , bgroup "container-build/packed"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ nf buildPK ks | m <- hashMs ]
    , bgroup "container-build/word"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ nf buildKW ks | m <- hashMs ]
    , bgroup "container-build/hashed"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ nf buildHashed ks | m <- hashMs ]
    , bgroup "container-build/intmap"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ nf buildIM ks | m <- hashMs ]
    , bgroup "container-build/ordmap"
        [ env (pure (mkKeys m)) $ \ks -> bench (label m) $ nf buildM ks | m <- hashMs ]

    ------------------------------------------------------------------
    -- Layer B2: lookup (map prebuilt in env; sum lookups of every key)
    ------------------------------------------------------------------
    , bgroup "container-lookup/tuple"
        [ env (pure (let ks = mkKeys m in (ks, buildHM ks))) $ \ ~(ks, mp) ->
            bench (label m) $ whnf (\m' -> foldl' (\a k -> a + HM.lookupDefault 0 k m') 0 ks) mp
        | m <- hashMs ]
    , bgroup "container-lookup/packed"
        [ env (pure (let ks = mkKeys m in (fmap PK ks, buildPK ks))) $ \ ~(ks, mp) ->
            bench (label m) $ whnf (\m' -> foldl' (\a k -> a + HM.lookupDefault 0 k m') 0 ks) mp
        | m <- hashMs ]
    , bgroup "container-lookup/word"
        [ env (pure (let ks = mkKeys m in (fmap (KW . packKey) ks, buildKW ks))) $ \ ~(ks, mp) ->
            bench (label m) $ whnf (\m' -> foldl' (\a k -> a + HM.lookupDefault 0 k m') 0 ks) mp
        | m <- hashMs ]
    , bgroup "container-lookup/intmap"
        [ env (pure (let ks = mkKeys m in (fmap (fromIntegral . packKey) ks :: [Int], buildIM ks))) $ \ ~(ks, mp) ->
            bench (label m) $ whnf (\m' -> foldl' (\a k -> a + IM.findWithDefault 0 k m') 0 ks) mp
        | m <- hashMs ]
    , bgroup "container-lookup/ordmap"
        [ env (pure (let ks = mkKeys m in (ks, buildM ks))) $ \ ~(ks, mp) ->
            bench (label m) $ whnf (\m' -> foldl' (\a k -> a + M.findWithDefault 0 k m') 0 ks) mp
        | m <- hashMs ]

    ------------------------------------------------------------------
    -- Layer B3: union with full key overlap (re-hashing on merge)
    ------------------------------------------------------------------
    , bgroup "container-union/tuple"
        [ env (pure (let ks = mkKeys m in (buildHM ks, buildHM ks))) $ \ ~(a, b) ->
            bench (label m) $ whnf (\(x, y) -> HM.size (HM.unionWith (+) x y)) (a, b)
        | m <- hashMs ]
    , bgroup "container-union/packed"
        [ env (pure (let ks = mkKeys m in (buildPK ks, buildPK ks))) $ \ ~(a, b) ->
            bench (label m) $ whnf (\(x, y) -> HM.size (HM.unionWith (+) x y)) (a, b)
        | m <- hashMs ]
    , bgroup "container-union/word"
        [ env (pure (let ks = mkKeys m in (buildKW ks, buildKW ks))) $ \ ~(a, b) ->
            bench (label m) $ whnf (\(x, y) -> HM.size (HM.unionWith (+) x y)) (a, b)
        | m <- hashMs ]
    , bgroup "container-union/hashed"
        [ env (pure (let ks = mkKeys m in (buildHashed ks, buildHashed ks))) $ \ ~(a, b) ->
            bench (label m) $ whnf (\(x, y) -> HM.size (HM.unionWith (+) x y)) (a, b)
        | m <- hashMs ]
    , bgroup "container-union/intmap"
        [ env (pure (let ks = mkKeys m in (buildIM ks, buildIM ks))) $ \ ~(a, b) ->
            bench (label m) $ whnf (\(x, y) -> IM.size (IM.unionWith (+) x y)) (a, b)
        | m <- hashMs ]
    ]
