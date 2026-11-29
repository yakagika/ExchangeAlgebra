{-# LANGUAGE GADTs #-}

-- | Compare journal norms with the original materialized union of note algebras.
module Journal.NormOracleSpec (runTests) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (unless)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Set as Set
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra ( Alg(Zero)
                               , CountUnit(..)
                               , Hat(..)
                               , HatBase(..)
                               , HatVal
                               , Redundant((.+), norm)
                               , (.@)
                               )
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import ExchangeAlgebra.Algebra.Value (MoneyDecimal, MoneyDouble(..))
import qualified ExchangeAlgebra.Journal.Core as Journal
import Support (genBase, genNNDouble)
import System.Exit (exitFailure)
import Test.QuickCheck

-- | The note key is an integer identifier with no arithmetic interpretation.
type NoteId = Int

-- | Keep the side and unit as independent components of each posting base.
type NoteAlg v = Alg v (HatBase CountUnit)

-- | A journal with scalar note keys and a shared set of posting units.
type TestJournal v = Journal.Journal NoteId v (HatBase CountUnit)

-- | One algebra supplied to a journal constructor at a specified note.
type NoteRow v = (NoteId, NoteAlg v)

-- | The original norm at 0fdcae5, Journal/Core/Representation.hs:585.
referenceNorm :: HatVal v => TestJournal v -> v
referenceNorm = norm . Internal.unionsMerge . Journal.toMap

-- | Three construction routes that put the note maps in different layers.
data JournalInput v
    = FromList [NoteRow v]
    | FromMap [NoteRow v]
    | Appended [NoteRow v] [NoteRow v]

-- | Single and multi-posting notes share a small set of bases and both sides.
-- Raw singletons additionally expose values rejected or erased by (.@).
genNotes :: HatVal v => Gen v -> [v] -> Gen [NoteAlg v]
genNotes amounts invalid = frequency
    [ (2, pure [])
    , (3, vectorOf 1 note)
    , (12, chooseInt (3, 10) >>= flip vectorOf note)
    ]
  where
    note = frequency
        [ (1, pure Zero)
        , (2, Internal.Single 0 . (:< Yen) <$> elements [Hat, Not, HatNot])
        , (3, Internal.Single <$> elements invalid <*> genBase)
        , (3, posting)
        , (5, Algebra.fromList <$> (chooseInt (2, 5) >>= flip vectorOf posting))
        ]
    posting = (.@) <$> amounts <*> genBase

-- | Vary note keys and construction. Two raw zero Single notes with the same
-- key survive in separate layers and materialize as an actual Zero note.
genInput :: HatVal v => Gen [NoteAlg v] -> Gen (JournalInput v)
genInput notes = frequency [(9, standard), (1, overlappingZeros)]
  where
    standard = do
        algebras <- notes
        keys     <- shuffle [0 .. length algebras - 1]
        let rows           = zip keys algebras
            (first, later) = splitAt ((length rows + 1) `div` 2) rows
        elements [FromList rows, FromMap rows, Appended first later]
    overlappingZeros = do
        note <- chooseInt (0, 10)
        pure $ Appended [(note, Internal.Single 0 (HatNot :< Yen))]
                        [(note, Internal.Single 0 (Not :< Dollar))]

-- | Include finite sums above the scalar range and opposing infinities, with
-- both floating representations driven by the same generator.
genFloatingNotes :: HatVal v => (Double -> v) -> Gen [NoteAlg v]
genFloatingNotes wrap = frequency
    [ (7, genNotes positive (map wrap [0 / 0, 1 / 0, -1, -maximumFinite]))
    , (2, pure [wrap maximumFinite .@ (Hat :< Yen), wrap maximumFinite .@ (Not :< Yen)])
    , (1, pure [Internal.Single (wrap (1 / 0)) (Hat :< Yen),
                Internal.Single (wrap (-1 / 0)) (Not :< Dollar)])
    ]
  where
    maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) 971
    positive = wrap <$> oneof
        [ (1 +) <$> genNNDouble
        , elements [0.01, encodeFloat 1 (-1074), 2 ^ (53 :: Int), maximumFinite]
        ]

-- | Observe floating equality including a NaN on both sides.
sameFloating :: Double -> Double -> Bool
sameFloating actual expected = (isNaN actual && isNaN expected) || actual == expected

-- | Measure exceptional values and prove overflow from finite input values
-- using a Rational sum independent of both norm implementations.
coverFloating :: (v -> Double) -> [v] -> Property -> Property
coverFloating unwrap values result =
      cover 5 (any isNaN amounts) "NaN"
    $ cover 5 (any (== 1 / 0) amounts) "+infinity"
    $ cover 2 (any (== 1 / 0) amounts && any (== (-1) / 0) amounts) "opposite infinities"
    $ cover 5 (any (\v -> v < 0 && not (isInfinite v)) amounts) "negative finite amount"
    $ cover 5 overflow "finite input sum rounds outside scalar range"
    $ result
  where
    amounts  = map unwrap values
    finite   = not (any (\v -> isInfinite v || isNaN v) amounts)
    rounded  = fromRational (sum (map toRational amounts)) :: Double
    overflow = finite && isInfinite rounded

-- | Check the norm and cover the observed notes, singleton values, shared
-- bases, and nonempty layer combinations. All samples stay below compaction.
propNorm :: HatVal v
         => Gen [NoteAlg v]
         -> (v -> v -> Bool)
         -> ([v] -> Property -> Property)
         -> Property
propNorm notes equal coverValues = checkCoverage $
    forAllBlind (genInput notes) $ \input ->
    let (base, delta) = case input of
            FromList rows    -> (mempty, fromRows rows)
            FromMap rows     -> (fromMapRows rows, mempty)
            Appended lhs rhs -> (fromMapRows lhs, fromRows rhs)
        journal = case input of
            FromList _    -> delta
            FromMap _     -> base
            Appended _ _ -> base .+ delta
        materialized = Journal.toMap journal
        noteCount    = HashMap.size materialized
        baseNotes    = Journal.toMap base
        deltaNotes   = Journal.toMap delta
        hasBase      = not (HashMap.null baseNotes)
        hasDelta     = not (HashMap.null deltaNotes)
        sharedByNotes = any (> 1) $ HashMap.fromListWith (+)
            [ (postingBase, 1 :: Int)
            | alg <- HashMap.elems materialized
            , postingBase <- Set.toList (postingBases alg)
            ]
        sharedAcrossLayers = not $ Set.disjoint (foldMap postingBases baseNotes)
                                               (foldMap postingBases deltaNotes)
        actual    = norm journal
        expected  = referenceNorm journal
        observed = [(key, Algebra.vals alg) | (key, alg) <- HashMap.toList materialized]
        mismatch = show observed ++ " produced " ++ show actual ++ ", expected " ++ show expected
    in cover 5 (noteCount == 0) "0 notes"
     $ cover 5 (noteCount == 1) "1 note"
     $ cover 15 (noteCount >= 3) "3+ notes"
     $ cover 3 (any Algebra.isZero materialized) "materialized Zero note"
     $ cover 15 (any isSingle materialized) "Single note"
     $ cover 10 sharedByNotes "same sided base in distinct notes"
     $ cover 5 sharedAcrossLayers "same sided base in both layers"
     $ cover 5 (any isZeroSingle materialized) "zero-valued Single note"
     $ cover 10 (hasBase && not hasDelta) "fromMap with empty delta"
     $ cover 10 (hasDelta && not hasBase) "fromList with empty base"
     $ cover 15 (hasBase && hasDelta) "addition with both layers"
     $ coverValues (concatMap snd observed)
     $ counterexample mismatch
     $ property (equal actual expected)
  where
    fromMapRows = Journal.fromMap . HashMap.fromList
    fromRows = Journal.fromList . map (uncurry (flip (Journal..|)))
    postingBases = Algebra.foldEntries (\bases _ postingBase -> Set.insert postingBase bases) Set.empty
    isSingle (Internal.Single _ _) = True
    isSingle _                     = False
    isZeroSingle (Internal.Single value _) = Algebra.isZeroValue value
    isZeroSingle _                         = False

-- | Fixed expectations check note addition, both sides, one rounding, exact
-- decimal order independence, and the legacy error for a malformed side.
testExamples :: IO ()
testExamples = do
    check "empty" 0 (norm (Journal.fromList [] :: TestJournal Double))
    let base  = Journal.fromMap (HashMap.singleton (1 :: NoteId) (7 .@ (Hat :< Yen)))
        delta = (8 .@ (Not :< Dollar)) Journal..| (2 :: NoteId)
    check "notes across both layers" (15 :: Double) (norm (base .+ delta))
    let overlap = (8 .@ (Not :< Yen)) Journal..| (1 :: NoteId)
    check "shared note across both layers" (15 :: Double) (norm (base .+ overlap))
    let zeroValue = Internal.Single (0 :: Double) (HatNot :< Yen)
        zeroBase  = Journal.fromMap (HashMap.singleton (1 :: NoteId) zeroValue)
        zeros     = zeroBase .+ (zeroValue Journal..| (1 :: NoteId))
    check "retained raw zero" True (any (not . Algebra.isZero) (Journal.toMap zeroBase))
    check "materialized Zero note" True (any Algebra.isZero (Journal.toMap zeros))
    check "no posting in raw zero note" 0 (norm zeroBase)
    check "no posting after merging zero notes" 0 (norm zeros)
    check "both sides without cancellation" (6 :: Double)
        (norm ((3 .@ (Not :< Yen) .+ 3 .@ (Hat :< Yen)) Journal..| (0 :: NoteId)))
    let threshold = 2 ^ (53 :: Int) :: Double
        amounts   = [threshold, 1, 1]
    check "round only the grand total" 9007199254740994 (norm (renote amounts))
    let decimalAmounts = [0.01, 12345, 0.999] :: [MoneyDecimal]
    check "exact decimals forward" 12346.009 (norm (renote decimalAmounts))
    check "exact decimals reversed" 12346.009 (norm (renote (reverse decimalAmounts)))
    let invalid = Internal.Single (5 :: Double) (HatNot :< Yen) Journal..| (0 :: NoteId)
    mapM_ checkMalformed [norm invalid, referenceNorm invalid]
  where
    renote amounts = Journal.fromList
        (zipWith (Journal..|) (map (.@ (Hat :< Yen)) amounts) [0 :: NoteId ..])
    check name expected actual = unless (actual == expected) $
        fail ("journal norm: " ++ name ++ " produced " ++ show actual
            ++ ", expected " ++ show expected)
    checkMalformed result = do
        outcome <- try (evaluate result)
        case outcome of
            Left err -> check "malformed HatNot" "called HatNot"
                (takeWhile (/= '\n') (displayException (err :: ErrorCall)))
            Right value -> fail ("journal norm accepted malformed HatNot: " ++ show value)

-- | Enforce the coverage thresholds for each concrete value type.
runTests :: IO ()
runTests = do
    testExamples
    run "Double" (propNorm (genFloatingNotes id) sameFloating (coverFloating id))
    let unwrap (MoneyDouble value) = value
        equalMoney left right = sameFloating (unwrap left) (unwrap right)
    run "MoneyDouble" (propNorm (genFloatingNotes MoneyDouble) equalMoney (coverFloating unwrap))
    let decimal             = (/ 100) . fromIntegral <$> chooseInt (1, 100000) :: Gen MoneyDecimal
        coverDecimal values = cover 10 (any (< 0) values) "negative finite amount"
    run "MoneyDecimal" (propNorm (genNotes decimal [-1, -0.01]) (==) coverDecimal)
    putStrLn "[PASS] journal norm oracle"
  where
    run name proposition = do
        putStrLn ("[LAW] journal norm oracle: " ++ name)
        result <- quickCheckResult proposition
        unless (isSuccess result) exitFailure
