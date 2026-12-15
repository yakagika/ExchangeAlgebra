{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -O0 #-}

-- | Construction and readout laws for the ordered terms of the redundant algebra.
module Algebra.RepresentationLawSpec (runTests) where

import Control.Exception ( ErrorCall
                         , displayException
                         , evaluate
                         , try
                         )
import Control.Monad (forM_)
import qualified Data.Binary as Binary
import qualified Data.Binary.Get as BinaryGet
import Data.Bits (testBit)
import qualified Data.ByteString.Lazy as Bytes
import Data.Char (toLower)
import Data.Decimal (DecimalRaw(Decimal))
import Data.Foldable (toList)
import qualified Data.HashMap.Strict as HM
import Data.List (intercalate, isInfixOf, mapAccumL)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Numeric (showHex)
import System.Environment (lookupEnv)
import qualified Test.QuickCheck as QC
import Test.QuickCheck ( Gen
                       , Property
                       , chooseInt
                       , conjoin
                       , counterexample
                       , elements
                       , forAll
                       , frequency
                       , once
                       , property
                       , vectorOf
                       , (===)
                       )

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import qualified ExchangeAlgebra.Accounting.Closing as Closing
import qualified ExchangeAlgebra.Accounting.Exchange as Exchange
import qualified ExchangeAlgebra.Accounting.Transfer as Transfer
import ExchangeAlgebra.Algebra
    ( Alg(Zero, (:@))
    , CountUnit(..)
    , Hat(..)
    , HatBase((:<))
    , HatBaseClass(..)
    , Hashable(..)
    , HatVal(..)
    , Nearly(..)
    , Redundant(..)
    , Rounding(..)
    , ValueError(NegativeValue)
    , Wild(..)
    , defaultTolerance
    , wildcard
    , (.@)
    )
import qualified ExchangeAlgebra.Algebra as EA
import qualified ExchangeAlgebra.Algebra.Core.Representation as Repr
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import qualified ExchangeAlgebra.Algebra.Transfer as AlgebraTransfer
import ExchangeAlgebra.Algebra.Value ( MoneyDecimal(..)
                                    , MoneyDouble(..)
                                    , RationalAccum(..)
                                    , rationalAddAccum
                                    , rationalRoundAccum
                                    )
import qualified ExchangeAlgebra.Journal as Journal
import Support ( SimHatBase2
               , assertEqual
               , genBase
               , genSide
               , quickProp
               )

-- | Check the laws and compare the base implementation's serialized observations.
runTests :: IO ()
runTests = do
    start <- getMonotonicTimeNSec
    runValueLaws "Double" castDoubleToWord64 doubleValue dyadicValue
    runValueLaws "MoneyDouble" moneyDoubleBits (MoneyDouble <$> doubleValue)
        (MoneyDouble <$> dyadicValue)
    runValueLaws "MoneyDecimal" show decimalValue decimalValue
    forM_ constructionCases $ \(label, expression) ->
        check label
            (constructionLaw castDoubleToWord64 (Just . show) expression)
    check "row shapes and interleaved term order" rowShapeLaw
    check "user-defined boxed values" boxedValueLaw
    check "colliding bases"
        (constructionLaw castDoubleToWord64 (Just . show) collisionExpression)
    check "equal bases with different displays"
        (constructionLaw castDoubleToWord64 (const Nothing) equivalentExpression)
    check "equal bases and classification keys use Eq" equivalentLaw
    check "colliding bases grouped by equal classification keys" collidingClassificationLaw
    check "nested wildcard projection" nestedLaw
    check "colliding bases" (genericReadoutLaw castDoubleToWord64
        [HatNot :< Wild, Not :< Exactly (FixtureId 1)]
        (interpret collisionExpression) (interpret collisionExpression))
    let tableResult = Transfer.mkTransferTable
            [(Sales, wildcard, wildcard, wildcard) Transfer..->
                (Deposits, wildcard, wildcard, wildcard) Transfer.|% Transfer.Relabel]
    table <- either (fail . show) pure tableResult
    quickProp "RepresentationLawSpec accounting Double" $
        forAll (genConstruction doubleValue accountBase) (accountLaw castDoubleToWord64 table)
    quickProp "RepresentationLawSpec accounting MoneyDouble" $
        forAll (genConstruction (MoneyDouble <$> doubleValue) accountBase)
            (accountLaw moneyDoubleBits table)
    quickProp "RepresentationLawSpec accounting MoneyDecimal" $
        forAll (genConstruction decimalValue accountBase) (accountLaw show table)
    runAccountGrouping "Double" castDoubleToWord64
    runAccountGrouping "MoneyDouble" moneyDoubleBits
    runAccountGrouping "MoneyDecimal" (show :: MoneyDecimal -> String)
    check "raw and overflow Double inputs" (invalidLaw castDoubleToWord64 id)
    check "raw and overflow MoneyDouble inputs" (invalidLaw moneyDoubleBits MoneyDouble)
    check "inputs of unequal size in both operand orders" asymmetricLaw
    check "large ledger readouts and transforms" largeLedgerLaw
    check "projection, filtering and bar at zero and one term" sparseLaw
    check "accounting success and failure paths" (accountBoundaryLaw table)
    check "postFromNetBy callback entries" postFromNetLaw
    check "collapseEntries and collapseNetEntries" collapseLaw
    check "Binary round trip" binaryRoundTripLaw
    check "exceptional maps retain their supplied terms" exceptionalMapLaw
    check "distinct NaN payloads survive readout and addition" nanPayloadLaw
    checkGolden
    check "split sums: Pair, foldEntries, toList, Binary and show" splitOrderLaw
    check "split sums: net and gross amounts" splitAmountsLaw
    check "split sums: journal notes, toAlg and norm" splitJournalLaw
    check "split and flat sums: transfer and closing entries" (splitAccountingLaw table)
    check "split and flat sums: invalid accounting input" (splitInvalidLaw table)
    check "split sums: sparse rows and rejected sides" splitBoundaryLaw
    check "split sums: decimal encodings per term" splitDecimalLaw
    check "sigma rows: differing sides and varying component positions" varyingShapeLaw
    checkWithCoverage "generated keys, sides and result shapes" labelledRowsLaw
    checkWithCoverage "generated transfer results" (transferCoverageLaw table)
    end <- getMonotonicTimeNSec
    putStrLn ("RepresentationLawSpec: " ++ show ((end - start) `div` 1000000) ++ " ms")

-- | A construction tree whose leaves can also be read without using Alg operations.
data Construction v b
    = Term v b                                     -- ^ A value and its full base.
    | Add (Construction v b) (Construction v b)    -- ^ Add with '.+'.
    | Append (Construction v b) (Construction v b) -- ^ Add with '<>'.
    | Concat [Construction v b]                    -- ^ Combine with 'mconcat'.
    | FromList [Construction v b]                  -- ^ Combine with 'EA.fromList'.
    | Sigma [Construction v b]                     -- ^ Sum over a list.
    | SigmaWhen [[Maybe (Construction v b)]]       -- ^ Sum selected cells in row order.
    | SigmaMap [(v, Construction v b)]              -- ^ Sum in key order, skipping zero weights.
    | Merge [Construction v b]                     -- ^ Combine with 'EA.unionsMerge'.
    | JournalSum [Construction v b]                -- ^ Sum into one note and extract the algebra.
    deriving (Show)

-- | Interpret a tree through the public construction functions.
interpret :: (HatVal v, HatBaseClass b) => Construction v b -> Alg v b
interpret = interpretWith id

-- | Transform the value returned by every child, including summation callbacks.
interpretWith :: (HatVal v, HatBaseClass b)
              => (Alg v b -> Alg v b)
              -> Construction v b
              -> Alg v b
interpretWith convert = go
  where
    go = interpretChildren (const convert) go

-- | Rebuild selected inputs at a construction node, numbering them from one.
interpretChildren :: (HatVal v, HatBaseClass b)
                  => (Int -> Alg v b -> Alg v b)
                  -> (Construction v b -> Alg v b)
                  -> Construction v b
                  -> Alg v b
interpretChildren convert evaluate expression =
    case expression of
        Term v b      -> v .@ b
        Add x y       -> child (1, x) .+ child (2, y)
        Append x y    -> child (1, x) <> child (2, y)
        Concat xs     -> mconcat (map child (number xs))
        FromList xs   -> EA.fromList (map child (number xs))
        Sigma xs      -> EA.sigma (number xs) child
        SigmaWhen xss -> EA.sigma2When (snd (mapAccumL numberRow 1 xss)) [0 .. width xss - 1]
                            (\row col -> M.member col row)
                            (\row col -> maybe Zero child (M.lookup col row))
        SigmaMap xs   -> EA.sigmaFromMap (M.map fst byIndex)
                            (\key _ -> maybe Zero (\(_, x) -> child (key, x))
                                (M.lookup key byIndex))
          where
            byIndex = M.fromList (reverse (number xs))
        Merge xs      -> EA.unionsMerge (map child (number xs))
        JournalSum xs -> Journal.toAlg (Journal.sigmaOn ("row" :: String) (number xs) child)
  where
    child (i, x) = convert i (evaluate x)
    number xs = zip [1 :: Int ..] xs
    width rows = maximum (0 : map length rows)
    numberRow start row = (start + length selected, M.fromList indexed)
      where
        selected = [(col, cell) | (col, Just cell) <- zip [0 :: Int ..] row]
        indexed = [(col, (i, cell)) | (i, (col, cell)) <- zip [start ..] selected]

-- | Read the terms directly from the tree, in its construction order.
reference :: (Eq v, Num v, HatBaseClass b) => Construction v b -> [(BasePart b, Hat, v)]
reference expression = case expression of
    Term v b
        | v == 0    -> []
        | otherwise -> [(base b, hat b, v)]
    Add x y       -> reference x ++ reference y
    Append x y    -> reference x ++ reference y
    Concat xs     -> concatMap reference xs
    FromList xs   -> concatMap reference xs
    Sigma xs      -> concatMap reference xs
    SigmaWhen xss -> concatMap (concatMap (maybe [] reference)) xss
    SigmaMap xs   -> concat [reference x | (weight, x) <- xs, weight /= 0]
    Merge xs      -> concatMap reference xs
    JournalSum xs -> concatMap reference xs

-- | Read each side of a map directly, including explicit zero terms.
terms :: HatBaseClass b => Alg v b -> [(BasePart b, Hat, v)]
terms Zero = []
terms (v :@ b) = [(base b, hat b, v)]
terms (Repr.AsMap entries _) =
    concatMap readPair (HM.toList entries)
  where
    readPair (b, pair) = [(b, Hat, v) | v <- toList (Internal._hatSide pair)]
                     ++ [(b, Not, v) | v <- toList (Internal._notSide pair)]

-- | Group terms by base and side and retain the encounter order in each group.
orderedTerms :: Ord b => (v -> a) -> (b -> Maybe String) -> [(b, Hat, v)]
             -> [(b, Hat, [(Maybe String, a)])]
orderedTerms value display entries =
    [(b, side, reverse values) | ((b, side), values) <- M.toAscList groups]
  where
    groups = M.fromListWith (++) (map groupEntry entries)
    groupEntry (b, side, v) = ((b, side), [(display b, value v)])

-- | Obtain a map-backed version of any composite result.
viaMap :: HatBaseClass b => Alg v b -> Alg v b
viaMap x = case x of
    Repr.AsMap m _ -> Internal.linerFromMap m
    _              -> x

-- | Bases whose complete and side-free forms can be serialized.
type WireBase b = (HatBaseClass b, Binary.Binary b, Binary.Binary (BasePart b))

-- | Observe the shape and the complete binary constructor tag.
shape :: (HatVal v, Binary.Binary v, WireBase b) => Alg v b -> (Int, Int)
shape x = (constructor, BinaryGet.runGet Binary.get (Binary.encode x))
  where
    constructor = case x of
        Zero              -> 0
        _ :@ _            -> 1
        Repr.AsMap _ _    -> 2

-- | Observe the shape and the ordered terms for bases with a unique display.
observe :: (HatVal v, Binary.Binary v, WireBase b)
        => (v -> a)
        -> Alg v b
        -> ((Int, Int), [(BasePart b, Hat, [(Maybe String, a)])])
observe value x = (shape x, orderedTerms value (Just . show) (terms x))

-- | Compare the public interpretation to the independent reference.
constructionLaw :: (HatVal v, HatBaseClass b, Eq a, Show a)
                => (v -> a)
                -> (BasePart b -> Maybe String)
                -> Construction v b
                -> Property
constructionLaw value display expression =
    orderedTerms value display (interpretTerms expression)
        === orderedTerms value display (reference expression)
  where
    interpretTerms = terms . interpret

-- | Check the grouping laws with the same sequence of inputs.
groupingLaw :: (HatVal v, Binary.Binary v, WireBase b, Eq a, Show a)
            => (v -> a)
            -> [Construction v b]
            -> Property
groupingLaw value inputs = conjoin
    [ counterexample "addition parenthesization" $
        readTerms ((x .+ y) .+ z) === readTerms (x .+ (y .+ z))
    , counterexample "sigma partitions" $ conjoin
        [ readTerms (EA.sigma inputs interpret)
            === readTerms (EA.sigma left interpret .+ EA.sigma right interpret)
        | i <- [0 .. length inputs]
        , let (left, right) = splitAt i inputs
        ]
    , counterexample "construction callbacks rebuilt from maps" $ conjoin
        [ observe value (interpret expression) === observe value (interpretWith viaMap expression)
        | expression <- constructionForms inputs
        ]
    , counterexample "construction with selected inputs rebuilt from maps" $ conjoin
        [ counterexample mode $
            observe value (interpret expression)
                === observe value (interpretChildren convert interpret expression)
        | expression <- constructionForms inputs
        , (mode, convert) <- [("all inputs", const viaMap), ("even-numbered inputs", convertEven)]
        ]
    ]
  where
    (x, y, z) = case map interpret inputs of
        a : b : rest -> (a, b, mconcat rest)
        [a]          -> (a, Zero, Zero)
        []           -> (Zero, Zero, Zero)
    readTerms = orderedTerms value (Just . show) . terms
    convertEven i input
        | even i    = viaMap input
        | otherwise = input

-- | Exercise each construction path over the same child expressions.
constructionForms :: Num v => [Construction v b] -> [Construction v b]
constructionForms xs =
    [ Concat xs
    , FromList xs
    , Sigma xs
    , SigmaWhen [[Just x, Nothing, Just x] | x <- xs]
    , SigmaMap (zip (cycle [0, 1, 2]) xs)
    , Merge xs
    , JournalSum xs
    ]

-- | Build small trees with sums, zero terms, and repeated bases.
genConstruction :: Num v => Gen v -> Gen b -> Gen (Construction v b)
genConstruction genValue genBasis = tree (2 :: Int)
  where
    leaf = Term <$> genValue <*> genBasis
    tree 0 = leaf
    tree depth = frequency
        [ (3, leaf)
        , (2, Add <$> child <*> child)
        , (2, Append <$> child <*> child)
        , (4, do
                count <- chooseInt (0, 4)
                children <- vectorOf count child
                elements (constructionForms children))
        ]
      where
        child = tree (depth - 1)

-- | Generate ordinary fractions and values with disparate floating-point magnitudes.
doubleValue :: Gen Double
doubleValue = frequency
    [ (8, dyadicValue)
    , (2, elements [0.1, 0.2, 1e-300, 2 ** 53, 1e100])
    ]

-- | Generate fractions whose small sums and scaled terms are exactly representable.
dyadicValue :: Gen Double
dyadicValue = (/ 4) . fromIntegral <$> chooseInt (0, 40)

-- | Generate decimal values with different scales.
decimalValue :: Gen MoneyDecimal
decimalValue = (/ 100) . fromIntegral <$> chooseInt (0, 1000)

-- | Compare the underlying IEEE 754 payload.
moneyDoubleBits :: MoneyDouble -> Word64
moneyDoubleBits (MoneyDouble v) = castDoubleToWord64 v

-- | A user-defined exact value with the default boxed storage.
newtype BoxedJPY = BoxedJPY Rational
    deriving newtype (Eq, Ord, Show, Num, Fractional, Real)

instance Nearly BoxedJPY where
    isNearly x y _ = x == y

instance HatVal BoxedJPY where
    zeroValue = 0
    valueError (BoxedJPY x)
        | x < 0     = Just NegativeValue
        | otherwise = Nothing
    showValue (BoxedJPY x) = show (fromRational x :: Double)

    newtype Accum BoxedJPY = BoxedJPYAccum RationalAccum
    emptyAccum = BoxedJPYAccum (RationalAccum 0)
    addAccum x (BoxedJPYAccum a) = BoxedJPYAccum (rationalAddAccum x a)
    mergeAccum (BoxedJPYAccum (RationalAccum a)) (BoxedJPYAccum (RationalAccum b)) =
        BoxedJPYAccum (RationalAccum (a + b))
    negateAccum (BoxedJPYAccum (RationalAccum a)) = BoxedJPYAccum (RationalAccum (negate a))
    signAccum (BoxedJPYAccum (RationalAccum a)) = Just (compare a 0)
    roundAccum (BoxedJPYAccum a) = rationalRoundAccum BoxedJPY a
    splitAccum (BoxedJPYAccum (RationalAccum a))
        | a > 0     = Just [BoxedJPY a]
        | otherwise = Nothing
    exactAccum (BoxedJPYAccum (RationalAccum a)) = Just a
    roundRational Nearest q = Just (BoxedJPY q)
    roundRational (ToMultipleOf (BoxedJPY u)) q
        | u > 0     = Just (BoxedJPY (u * fromInteger (round (q / u))))
        | otherwise = Nothing

-- | Check exact readouts of user-defined values across construction paths.
boxedValueLaw :: Property
boxedValueLaw = conjoin
    [ constructionLaw id (const Nothing) (Sigma rows)
    , sameVia "ordered terms" readTerms ledger
    , sameVia "norm" norm ledger
    , norm ledger === 1 + 1 / 7
    ]
  where
    rows :: [Construction BoxedJPY (HatBase CountUnit)]
    rows =
        [ FromList [Term (1 / 3) (Not :< Yen), Term (1 / 7) (Hat :< Dollar)]
        , Term (2 / 3) (Not :< Yen)
        ]
    ledger = interpret (Sigma rows)
    readTerms = orderedTerms id (const Nothing) . terms

-- | Run a named fixed test through the same reporting harness as the generated laws.
check :: String -> Property -> IO ()
check label = quickProp ("RepresentationLawSpec " ++ label) . once

-- | Exercise one-component bases and the three supported value types.
runValueLaws :: (HatVal v, Binary.Binary v, Eq a, Show a)
             => String
             -> (v -> a)
             -> Gen v
             -> Gen v
             -> IO ()
runValueLaws label value genValue genExactValue = do
    quickProp (prefix "vals and bases match toList") $
        forAll expression $ \tree ->
            let x = interpret tree
                ts = EA.toList x
            in conjoin [ map value (EA.vals x) === map (value . EA._val) ts
                       , EA.bases x === map EA._hatBase ts ]
    quickProp (prefix "fromList . toList round trip") $
        forAll expression $ \tree ->
            let x = interpret tree in EA.fromList (EA.toList x) === x
    quickProp (prefix "toList preserves addition order per base and side") $
        forAll ((,) <$> expression <*> expression) $ \(left, right) ->
            let x = interpret left
                y = interpret right
                listed = groupByHatBase . map (\term -> (EA._hatBase term, value (EA._val term))) . EA.toList
            in listed (x .+ y) === M.unionWith (++) (listed x) (listed y)
    quickProp (prefix "reference construction") $
        forAll expression (constructionLaw value (Just . show))
    quickProp (prefix "grouping and construction callbacks") $
        forAll (vectorOf 4 expression) (groupingLaw value)
    quickProp (prefix "generic readouts and transforms") $
        forAll ((,) <$> expression <*> expression) $ \(left, right) ->
            genericReadoutLaw value [Not :< Yen, HatNot :< CountUnit] (interpret left) (interpret right)
    quickProp (prefix "involution, distribution and bar idempotence") $
        forAll ((,) <$> expression <*> expression) $ \(left, right) ->
            axioms value (interpret left) (interpret right)
    quickProp (prefix "norm additivity for exactly representable sums") $
        forAll ((,) <$> exactExpression <*> exactExpression) $ \(left, right) ->
            normAdditivity value (interpret left) (interpret right)
  where
    expression = genConstruction genValue genBase
    exactExpression = genConstruction genExactValue genBase
    prefix name = "RepresentationLawSpec " ++ name ++ " " ++ label

-- | Compare one function on an algebra and its map reconstruction.
sameVia :: (HatBaseClass b, Eq a, Show a) => String -> (Alg v b -> a) -> Alg v b -> Property
sameVia label f x = counterexample label (f x === f (viaMap x))

-- | Compare a binary operation with each nonempty choice of reconstructed inputs.
sameVia2 :: (HatBaseClass b, Eq a, Show a)
         => String
         -> (Alg v b -> Alg v b -> a)
         -> Alg v b
         -> Alg v b
         -> Property
sameVia2 label f x y = counterexample label $ conjoin
    [ counterexample "left"  (f x y === f (viaMap x) y)
    , counterexample "right" (f x y === f x (viaMap y))
    , counterexample "both"  (f x y === f (viaMap x) (viaMap y))
    ]

-- | Check the actual order of terms returned as singleton algebras.
listedTerms :: HatBaseClass b => (v -> a) -> [Alg v b] -> [(BasePart b, Hat, a)]
listedTerms value = map readTerm . concatMap terms
  where
    readTerm (b, side, v) = (b, side, value v)

-- | Compare public constructions, transformations, and readouts for lawful bases.
genericReadoutLaw :: (HatVal v, Binary.Binary v, WireBase b, Eq a, Show a)
          => (v -> a)
          -> [b]
          -> Alg v b
          -> Alg v b
          -> Property
genericReadoutLaw value queries x y = conjoin
    [ sameVia2 ".+" (\a b -> result (a .+ b)) x y
    , sameVia2 "<>" (\a b -> result (a <> b)) x y
    , sameVia2 "==" (==) x y
    , sameVia2 "compare" compare x y
    , sameVia "isZero" EA.isZero x
    , sameVia "norm" (value . norm) x
    , sameVia ".^" (result . (.^)) x
    , sameVia "0 .*" (result . (0 .*)) x
    , sameVia "1 .*" (result . (1 .*)) x
    , sameVia "1.5 .*" (result . (1.5 .*)) x
    , sameVia "proj concrete" (result . EA.proj (take 1 queries)) x
    , sameVia "proj wildcard" (result . EA.proj (drop 1 queries)) x
    , sameVia "filter" (result . EA.filter keepPosting) x
    , sameVia "decBy" (entries . EA.decBy (Just . hat)) x
    , sameVia "projNetNorm" (value . EA.projNetNorm queries) x
    , sameVia "balanceBy" (value . EA.balanceBy (take 1 queries) (drop 1 queries)) x
    , sameVia "balanceMapBy" (M.toAscList . M.map value . EA.balanceMapBy Just) x
    , sameVia "netPairMapBy" (M.toAscList . M.map pairValues . EA.netPairMapBy Just) x
    , sameVia "bar" (result . bar) x
    , sameVia ".-" (result . (.-)) x
    , sameVia "compress" (result . compress) x
    , sameVia "toList" (map result . EA.toList) x
    , sameVia "vals" (map value . EA.vals) x
    , sameVia "bases" (map (\b -> (b, show b)) . EA.bases) x
    , sameVia "foldEntries" folded x
    , sameVia "Binary.encode" Binary.encode x
    , sameVia "show" show x
    , sameVia "toASCList" (map result . EA.toASCList) x
    , sameVia "map" (result . EA.map relabelTerm) x
    , sameVia "mapPosting" (result . EA.mapPosting (\v b -> (v + 1, revHat b))) x
    , sameVia "mapMaybePosting" (result . EA.mapMaybePosting keepTerm) x
    , sameVia "mapBasePart" (result . EA.mapBasePart relabelBase) x
    , sameVia "extendBy" (result . EA.extendBy duplicateTerm) x
    , counterexample "extendBy callback rebuilt from map" $
        result (EA.extendBy duplicateTerm x)
            === result (EA.extendBy (\v b -> viaMap (duplicateTerm v b)) (viaMap x))
    , sameVia "barWithin" (result . barWithin defaultTolerance) x
    , sameVia "foldEntriesToMap" (M.toAscList . M.map value . EA.foldEntriesToMap collect) x
    ]
  where
    result = observe value
    pairValues (a, b) = (value a, value b)
    entries = M.toAscList . M.map result
    folded = groupByHatBase . reverse . EA.foldEntries (\acc v b -> (b, (value v, show b)) : acc) []
    keep v = v > 2
    keepPosting (v :@ _) = keep v
    keepPosting _        = False
    keepTerm v b
        | keep v    = Just (v, revHat b)
        | otherwise = Nothing
    relabelTerm (v :@ b) = (v + 1) .@ revHat b
    relabelTerm other    = other
    duplicateTerm v b = v .@ b .+ (v + 1) .@ b
    collect v b = Just (base b, v)
    relabelBase b = case queries of
        destination : _ -> base destination
        []              -> b

-- | Generate account bases with both concrete elements and inapplicable elements.
accountBase :: Gen SimHatBase2
accountBase = do
    side <- genSide
    title <- elements [Cash, Sales, Deposits, Products, Building, AccountsPayable]
    owner <- elements [-1, 1, 2]
    counterparty <- elements [-1, 1, 2]
    unit <- elements [Yen, Dollar, CountUnit]
    pure (side :< (title, owner, counterparty, unit))

-- | Compare the accounting projections, exact readouts, transfers, and closing.
accountLaw :: (HatVal v, Binary.Binary v, Eq a, Show a)
           => (v -> a)
           -> Transfer.TransferTable SimHatBase2
           -> Construction v SimHatBase2
           -> Property
accountLaw value table expression = conjoin
    [ genericReadoutLaw value queries ledger (1 .@ Not :< (Cash, 1, 2, Yen))
    , constructionLaw value (Just . show) expression
    , conjoin
        [ sameVia label (result . projection) ledger
        | (label, projection) <- projections
        ]
    , sameVia "Exchange.balance" Exchange.balance ledger
    , sameVia "Exchange.diffRL" (difference . Exchange.diffRL) ledger
    -- balanceWithin returns Bool. diffRLWithin exposes the amount to the strict observation.
    , sameVia "balanceWithin" (Exchange.balanceWithin defaultTolerance) ledger
    , sameVia "diffRLWithin" (difference . Exchange.diffRLWithin defaultTolerance) ledger
    , sameVia "transferEntriesWith"
        (fmap result . Transfer.transferEntriesWith Nearest table) ledger
    , sameVia "transferEntriesBy" (fmap journalResult . transferJournal) ledger
    , sameVia "closingEntries" (closingResult . Closing.closingEntries) ledger
    ]
  where
    ledger = interpret expression
    queries = [Not :< (Cash, 1, 2, Yen), HatNot :< (Sales, wildcard, 2, wildcard)]
    result = observe value
    difference (side, amount) = (side, value amount)
    transferJournal x = Transfer.transferEntriesBy id table (x Journal..| ("Period" :: String))
    journalResult journal = M.toAscList . M.fromList . HM.toList $
        HM.map result (Journal.toMap journal)
    projections =
        [ ("decL", Exchange.decL)
        , ("decR", Exchange.decR)
        , ("decP", Exchange.decP)
        , ("decM", Exchange.decM)
        , ("projByAccountTitle", Exchange.projByAccountTitle Sales)
        , ("projCredit", Exchange.projCredit)
        , ("projDebit", Exchange.projDebit)
        , ("projCurrentAssets", Exchange.projCurrentAssets)
        , ("projFixedAssets", Exchange.projFixedAssets)
        , ("projDeferredAssets", Exchange.projDeferredAssets)
        , ("projCurrentLiability", Exchange.projCurrentLiability)
        , ("projFixedLiability", Exchange.projFixedLiability)
        , ("projNonContraCreditEquity", Exchange.projNonContraCreditEquity)
        , ("projContraAssets", Exchange.projContraAssets)
        , ("projContra", Exchange.projContra)
        ]
    closingResult (Right x) = Right (result x)
    closingResult (Left (Closing.InvalidClosingTarget title reason)) =
        Left (Left (title, reason))
    closingResult (Left (Closing.ClosingTransferError problem)) = case problem of
        AlgebraTransfer.NonFiniteBalance basis    -> Left (Right (Left basis))
        AlgebraTransfer.NonFiniteResult _ _ basis -> Left (Right (Right basis))

-- | Fix both the normal and invalid-ledger branches of transfer and closing.
accountBoundaryLaw :: Transfer.TransferTable SimHatBase2 -> Property
accountBoundaryLaw table = conjoin
    [ counterexample "valid transfer" $ sameVia "transferEntriesWith Right" transfer valid
    , counterexample "invalid transfer" $ sameVia "transferEntriesWith Left" transfer invalid
    , counterexample "valid journal" $ sameVia "transferEntriesBy Right" transferJournal valid
    , counterexample "invalid journal" $ sameVia "transferEntriesBy Left" transferJournal invalid
    , counterexample "closing error constructor and basis" $
        sameVia "closingEntries Left" closing invalid
    , property (case transfer valid of Right _ -> True; Left _ -> False)
    , property (case transfer invalid of Left (Transfer.InvalidPosting _ _) -> True; _ -> False)
    , property (case transferJournal invalid of Left _ -> True; Right _ -> False)
    , closing invalid === Just (Not :< sales)
    ]
  where
    sales  = (Sales, 1, 2, Yen)
    valid  = (4 .@ Not :< sales) .+ (1 .@ Hat :< sales) :: Alg Double SimHatBase2
    invalid = Internal.linerFromMap (HM.singleton sales (Internal.NotOne (1 / 0)))
    transfer = fmap (observe castDoubleToWord64) . Transfer.transferEntriesWith Nearest table
    transferJournal x = fmap journalResult $
        Transfer.transferEntriesBy id table (x Journal..| ("Period" :: String))
    journalResult journal = M.toAscList . M.fromList . HM.toList $
        HM.map (observe castDoubleToWord64) (Journal.toMap journal)
    closing x = case Closing.closingEntries x of
        Left (Closing.ClosingTransferError (AlgebraTransfer.NonFiniteBalance basis)) -> Just basis
        _ -> Nothing

-- | Test the identities for side reversal, scalar distribution, and reduction.
axioms :: (HatVal v, Eq a, Show a)
       => (v -> a)
       -> Alg v (HatBase CountUnit)
       -> Alg v (HatBase CountUnit)
       -> Property
axioms value x y = conjoin
    [ laws a b | (a, b) <- [(x, y), (viaMap x, viaMap y)] ]
  where
    readTerms = orderedTerms value (Just . show) . terms
    laws a b = conjoin
        [ counterexample "Hat involution" $
            readTerms ((.^) ((.^) a)) === readTerms a
        , counterexample "scalar distribution" $ conjoin
            [ readTerms (k .* (a .+ b)) === readTerms ((k .* a) .+ (k .* b))
            | k <- [0, 1, 1.5]
            ]
        , counterexample "bar idempotent" $
            readTerms (bar (bar a)) === readTerms (bar a)
        ]

-- | Compare norm readouts when no intermediate rounding is required.
normAdditivity :: (HatVal v, Eq a, Show a)
               => (v -> a)
               -> Alg v (HatBase CountUnit)
               -> Alg v (HatBase CountUnit)
               -> Property
normAdditivity value x y = conjoin
    [ value (norm (a .+ b)) === value (EA.sumValues [norm a, norm b])
    | (a, b) <- [(x, y), (viaMap x, viaMap y)]
    ]

-- KNOWN: For Double and MoneyDouble, norm rounds before returning its value.
-- With T = 2^53, x containing T and 1, and y containing 1, norm (x .+ y)
-- returns T + 2 while sumValues [norm x, norm y] returns T.

-- | A concrete element with a deliberately constant hash.
newtype FixtureId = FixtureId Int
    deriving (Eq, Ord, Show)

instance Hashable FixtureId where
    hashWithSalt salt _ = salt

instance Binary.Binary FixtureId where
    put (FixtureId number) = Binary.put number
    get = FixtureId <$> Binary.get

instance Journal.Note FixtureId where
    plank = FixtureId 0

-- | Equal spellings share the same comparison and hash key.
newtype CaseInsensitive = CaseInsensitive String
    deriving (Show)

-- | Canonical key used by equality, ordering, and hashing.
lowerKey :: CaseInsensitive -> String
lowerKey (CaseInsensitive name) = map toLower name

instance Eq CaseInsensitive where
    a == b = lowerKey a == lowerKey b

instance Ord CaseInsensitive where
    compare a b = compare (lowerKey a) (lowerKey b)

instance Hashable CaseInsensitive where
    hashWithSalt salt = hashWithSalt salt . lowerKey

instance Binary.Binary CaseInsensitive where
    put (CaseInsensitive name) = Binary.put name
    get = CaseInsensitive <$> Binary.get

-- | Give distinct keys the same hash and repeat one key on both sides.
collisionExpression :: Construction Double (HatBase (Wild FixtureId))
collisionExpression = Sigma
    [ Term 1 (Not :< Exactly (FixtureId 2))
    , Term 2 (Not :< Exactly (FixtureId 1))
    , Term 3 (Not :< Exactly (FixtureId 2))
    , Term 4 (Hat :< Exactly (FixtureId 1))
    ]

-- | Use two displays of one equal base and two independently computed equal values.
equivalentExpression :: Construction Double (HatBase (Wild CaseInsensitive))
equivalentExpression = Add
    (Term (1 + 2) (Not :< Exactly (CaseInsensitive "Cash")))
    (Term 3 (Not :< Exactly (CaseInsensitive "CASH")))

-- | Use Eq for bases and keys whose retained spelling can vary.
equivalentLaw :: Property
equivalentLaw = conjoin
    [ sameVia "equal base representatives" result ledger
    , sameVia "projection through an equivalent spelling"
        (result . EA.proj [Not :< Exactly (CaseInsensitive "cash")]) ledger
    , sameVia "decBy equal keys" (M.toAscList . M.map result . EA.decBy (const (Just lower))) ledger
    , sameVia "decBy classifier returns two spellings"
        (M.toAscList . M.map observeLedger . EA.decBy (classify . base)) distinct
    , sameVia "balanceMapBy classifier returns two spellings"
        (M.toAscList . M.map castDoubleToWord64 . EA.balanceMapBy classify) distinct
    , sameVia "netPairMapBy classifier returns two spellings"
        (M.toAscList . M.map bitsPair . EA.netPairMapBy classify) distinct
    , M.size (EA.decBy (classify . base) distinct) === 1
    ]
  where
    ledger = interpret equivalentExpression
    result x = (shape x, orderedTerms castDoubleToWord64 (const Nothing) (terms x))
    distinct = interpret (Sigma [Term 1 (Not :< Yen), Term 2 (Not :< Dollar)])
    observeLedger = observe castDoubleToWord64
    lower = CaseInsensitive "cash"
    classify Yen = Just lower
    classify _   = Just (CaseInsensitive "CASH")
    bitsPair (a, b) = (castDoubleToWord64 a, castDoubleToWord64 b)

-- | Group colliding bases under two spellings of the same classification key.
collidingClassificationLaw :: Property
collidingClassificationLaw = conjoin
    [ counterexample "distinct bases have the same hash" $ conjoin
        [ (p == q) === False
        , hashWithSalt 0 p === hashWithSalt 0 q
        ]
    , counterexample "balanceMapBy" $ conjoin
        [ sameVia "addition" balances added
        , balances added === balances summed
        , balances added === [(key, 3)]
        ]
    , counterexample "netPairMapBy" $ conjoin
        [ sameVia "addition" netPairs added
        , netPairs added === netPairs summed
        , netPairs added === [(key, (7, 4))]
        ]
    , counterexample "decBy" $ conjoin
        [ sameVia "addition" groups added
        , groups added === groups summed
        , groups added === [(key, expectedTerms)]
        ]
    ]
  where
    p   = Exactly (FixtureId 1)
    q   = Exactly (FixtureId 2)
    key = CaseInsensitive "cash"
    classify :: Wild FixtureId -> Maybe CaseInsensitive
    classify basis
        | basis == p = Just key
        | otherwise  = Just (CaseInsensitive "CASH")
    row :: Wild FixtureId -> Alg Double (HatBase (Wild FixtureId))
    row basis
        | basis == p = (2 .@ Not :< basis) .+ (5 .@ Not :< basis)
        | otherwise  = (1 .@ Hat :< basis) .+ (3 .@ Hat :< basis)
    added    = row p .+ row q
    summed   = EA.sigma [p, q] row
    balances = M.toAscList . EA.balanceMapBy classify
    netPairs = M.toAscList . EA.netPairMapBy classify
    groups   = M.toAscList . M.map (orderedTerms id (const Nothing) . terms)
             . EA.decBy (classify . base)
    expectedTerms =
        [ (p, Not, [(Nothing, 2), (Nothing, 5)])
        , (q, Hat, [(Nothing, 1), (Nothing, 3)])
        ]

-- | Match a wildcard inside a nested tuple without selecting an inapplicable
-- ledger element on a concrete component.
nestedLaw :: Property
nestedLaw = conjoin
    [ sameVia "proj nested wildcard" (result . EA.proj [query]) ledger
    , result (EA.proj [query] ledger) === result (EA.proj
        [Not :< (("a", "b"), "c"), Hat :< (("a", ""), "c")] ledger)
    ]
  where
    result = observe castDoubleToWord64
    query = HatNot :< (("a", ""), "c")
    ledger = interpret (Sigma
        [ Term 1 (Not :< (("a", "b"), "c"))
        , Term 2 (Hat :< (("a", ""), "c"))
        , Term 4 (Not :< (("", "b"), "c"))
        ]) :: Alg Double (HatBase ((Text.Text, Text.Text), Text.Text))

-- | Force both sparse output shapes from a composite ledger.
sparseLaw :: Property
sparseLaw = conjoin
    [ conjoin
        [ sameVia ("sparse " ++ label) (observe castDoubleToWord64 . project) input
        , length (terms (project input)) === survivors
        ]
    | (label, project, input, survivors) <- sparseCases
    ]
  where
    sparseCases =
        [ ("filter zero", EA.filter (const False), ledger, 0)
        , ("filter one", EA.filter keepLarge, ledger, 1)
        , ("proj zero", EA.proj [Not :< Dollar], ledger, 0)
        , ("proj one", EA.proj [Hat :< Yen], ledger, 1)
        , ("bar zero", bar, offsetting, 0)
        , ("bar one", bar, ledger, 1)
        , ("compress retains both sides", compress, offsetting, 2)
        ]
    keepLarge (v :@ _) = v > 2
    keepLarge _        = False
    offsetting = (1 .@ Not :< Yen) .+ (1 .@ Hat :< Yen)
    ledger = (3 .@ Not :< Yen) .+ (1 .@ Hat :< Yen) :: Alg Double (HatBase CountUnit)

-- | Exercise bit-sensitive inputs admitted by the internal constructor or by overflow.
invalidLaw :: (HatVal v, Binary.Binary v, Eq a, Show a)
           => (v -> a)
           -> (Double -> v)
           -> Property
invalidLaw value inject = conjoin
    [ counterexample label $ conjoin
        [ sameVia "shape and stored terms" result x
        , sameVia "norm" (value . norm) x
        , sameVia "filter" (result . EA.filter (const True)) x
        , sameVia "proj" (result . EA.proj [HatNot :< Yen]) x
        , sameVia "bar" (result . bar) x
        , sameVia "Binary.encode" Binary.encode x
        ]
    | (label, x) <- invalidInputs inject
    ]
  where
    result = observe value

-- | Share the raw inputs between the map comparisons and the golden observations.
invalidInputs :: forall v. HatVal v => (Double -> v) -> [(String, Alg v (HatBase CountUnit))]
invalidInputs inject =
    [ ("raw +0", raw 0)
    , ("raw -0", raw (-0.0))
    , ("raw negative", raw (-1))
    , ("raw NaN", raw (castWord64ToDouble 0x7ff8000000000042))
    , ("raw infinity", raw (1 / 0))
    , ("raw wildcard side", Internal.Single 3 (HatNot :< Yen))
    , ("scalar overflow", 2 .* (inject 1e308 .@ Not :< Yen .+ 3 .@ Hat :< Dollar))
    ]
  where
    raw :: Double -> Alg v (HatBase CountUnit)
    raw v = Internal.Single (inject v) (Not :< Yen)

-- | A six-term sale row with synthetic parties and amounts.
saleRow :: v -> Int -> Int -> Construction v SimHatBase2
saleRow amount buyer seller = FromList (saleTerms amount buyer seller)

-- | Terms in sale row order.
saleTerms :: v -> Int -> Int -> [Construction v SimHatBase2]
saleTerms amount buyer seller =
    [ Term amount (Not :< (Products, buyer, seller, Amount))
    , Term amount (Hat :< (Products, seller, buyer, Amount))
    , Term amount (Not :< (Cash, seller, buyer, Yen))
    , Term amount (Hat :< (Cash, buyer, seller, Yen))
    , Term amount (Not :< (Sales, seller, buyer, Yen))
    , Term amount (Hat :< (Sales, buyer, seller, Yen))
    ]

-- | Put a row with one zero amount between two fully populated rows.
saleRowsWithZero :: Num v
                 => Int
                 -> v
                 -> Int
                 -> Int
                 -> [Construction v SimHatBase2]
saleRowsWithZero zeroIndex amount buyer seller =
    [ saleRow amount buyer seller
    , FromList (zipWith clear [1 ..] (saleTerms (amount + 1) buyer seller))
    , saleRow (amount + 2) buyer seller
    ]
  where
    clear i (Term _ basis) | i == zeroIndex = Term 0 basis
    clear _ term = term

-- | Vary the zero position, amount, and parties in the four-component bases.
genSaleRowsWithZero :: Num v => Gen [Construction v SimHatBase2]
genSaleRowsWithZero = do
    zeroIndex <- chooseInt (1, 6)
    amount <- fromIntegral <$> chooseInt (1, 40)
    buyer <- chooseInt (1, 4)
    seller <- chooseInt (1, 4)
    pure (saleRowsWithZero zeroIndex amount buyer seller)

-- | Check grouping, partial-zero rows, and map substitutions on account bases.
runAccountGrouping :: (HatVal v, Binary.Binary v, Eq a, Show a)
                   => String -> (v -> a) -> IO ()
runAccountGrouping name value =
    quickProp ("RepresentationLawSpec account grouping with a partial-zero row " ++ name) $
        forAll genSaleRowsWithZero $ \rows -> conjoin
            [ constructionLaw value (Just . show) (Sigma rows)
            , groupingLaw value rows
            ]

-- | Cover small and large lists of repeated and distinct rows.
constructionCases :: [(String, Construction Double SimHatBase2)]
constructionCases =
    [ ("100 repeated six-term rows", Sigma (map repeatedRow [1 .. 100]))
    , ("same buyer and seller", saleRow 17 2 2)
    , ("zero-value row", saleRow 0 2 3)
    , ("partial-zero row between complete rows", Sigma (saleRowsWithZero 4 17 2 3))
    , ("interleaved A/B/A with an overlapping cell", Merge interleavedRows)
    , ("more than 300 row shapes", Sigma distinctRows)
    , ("four values in one cell", JournalSum (map cashTerm [1, 2, 3, 4]))
    , ("two terms then 1200 terms", Add smallLedger largeLedger)
    , ("1200 terms then two terms", Add largeLedger smallLedger)
    ]
  where
    repeatedRow :: Int -> Construction Double SimHatBase2
    repeatedRow i = saleRow (fromIntegral i) (1 + i `mod` 3) (11 + i `mod` 3)

-- | A term on the cell shared by the interleaved rows.
cashTerm :: Double -> Construction Double SimHatBase2
cashTerm value = Term value (Not :< (Cash, 2, 1, Yen))

-- | Alternate side order while writing every row to the same Not cell.
interleavedRows :: [Construction Double SimHatBase2]
interleavedRows = [notThenHat 1, hatThenNot, notThenHat 3]
  where
    notThenHat :: Double -> Construction Double SimHatBase2
    notThenHat amount = Concat [cashTerm amount, Term amount (Hat :< (Cash, 1, 2, Yen))]
    hatThenNot = Concat [Term 2 (Hat :< (Products, 1, 2, Amount)), cashTerm 2]

-- | Encode each row's shape in the sides of nine populated positions.
distinctRows :: [Construction Double SimHatBase2]
distinctRows = map distinctRow [1 .. 305]
  where
    distinctRow :: Int -> Construction Double SimHatBase2
    distinctRow shapeCode = FromList
        [ Term 2 (side :< (title, 1, 2, Yen))
        | (bit, title) <- zip [0 ..] shapeTitles
        , let side = toSide (testBit shapeCode bit)
        ]
    toSide :: Bool -> Hat
    toSide True  = Hat
    toSide False = Not
    shapeTitles =
        [ Sales
        , Cash
        , Deposits
        , Products
        , Building
        , AccountsPayable
        , RetainedEarnings
        , RentExpense
        , PrepaidExpenses
        ]

-- | Check input shapes in row order and the output order on the shared Not side.
rowShapeLaw :: Property
rowShapeLaw = conjoin
    [ map rowSides interleavedRows === [[Not, Hat], [Hat, Not], [Not, Hat]]
    , map (length . rowSides) distinctRows === replicate 305 9
    , Set.size (Set.fromList (map rowSides distinctRows)) === 305
    , sharedValues === [1, 2, 3]
    ]
  where
    rowSides :: Construction Double SimHatBase2 -> [Hat]
    rowSides row = [side | (_, side, _) <- reference row]
    sharedValues =
        [ value
        | (basis, Not, value) <- terms (interpret (Merge interleavedRows))
        , basis == (Cash, 2, 1, Yen)
        ]

-- | A short sequence on a cell that also occurs in the longer ledger.
smallLedger :: Construction Double SimHatBase2
smallLedger = Append (term 2001) (term 2002)
  where
    term value = Term value (Not :< (Cash, 11, 1, Yen))

-- | Two hundred six-term rows with repeated subjects and bases.
largeLedger :: Construction Double SimHatBase2
largeLedger = Merge
    [ saleRow (fromIntegral i) (1 + i `mod` 3) (11 + i `mod` 3)
    | i <- [1 .. 200]
    ]

-- | Compare all three map substitutions with the short operand on either side.
asymmetricLaw :: Property
asymmetricLaw = conjoin
    [ sameVia2 "small left" add small large
    , sameVia2 "small right" add large small
    ]
  where
    add x y = observe castDoubleToWord64 (x .+ y)
    small = interpret smallLedger
    large = interpret largeLedger

-- | Observe readouts and transformations of a 1200-term account ledger.
largeLedgerLaw :: Property
largeLedgerLaw = conjoin
    [ length (terms ledger) === 1200
    , sameVia "norm" (castDoubleToWord64 . norm) ledger
    , sameVia "bar" (result . bar) ledger
    , sameVia "compress" (result . compress) ledger
    , sameVia "proj concrete" (result . EA.proj concrete) ledger
    , sameVia "proj wildcard" (result . EA.proj patternBases) ledger
    , sameVia "filter" (result . EA.filter keep) ledger
    , sameVia "balanceBy" (castDoubleToWord64 . EA.balanceBy concrete patternBases) ledger
    , sameVia ".^" (result . (.^)) ledger
    , sameVia "0 .*" (result . (0 .*)) ledger
    , sameVia "1 .*" (result . (1 .*)) ledger
    , sameVia "1.5 .*" (result . (1.5 .*)) ledger
    ]
  where
    ledger = interpret largeLedger
    result = observe castDoubleToWord64
    concrete = [Not :< (Cash, 11, 1, Yen)]
    patternBases = [HatNot :< (Sales, wildcard, 1, wildcard)]
    keep (v :@ _) = v > 100
    keep _        = False

-- | A composite ledger with two bases and repeated terms on one side.
transferInput :: Alg Double (HatBase CountUnit)
transferInput = (5 .@ Not :< Yen)
             .+ (3 .@ Not :< Yen)
             .+ (2 .@ Hat :< Yen)
             .+ (4 .@ Hat :< Dollar)

-- | Rebuild the input ledger and the composite results of the net posting callback.
postFromNetLaw :: Property
postFromNetLaw = conjoin
    [ sameVia "input ledger" (readResult . runPost id) transferInput
    , sameVia "input ledger with rebuilt callbacks" (readResult . runPost viaMap) transferInput
    , readResult (runPost viaMap transferInput) === readResult (runPost id transferInput)
    , readResult (runPost id transferInput) ===
        [(Amount, Not, [(Nothing, 6), (Nothing, 7), (Nothing, 4), (Nothing, 5)])]
    ]
  where
    runPost :: (Alg Double (HatBase CountUnit) -> Alg Double (HatBase CountUnit))
            -> Alg Double (HatBase CountUnit)
            -> Alg Double (HatBase CountUnit)
    runPost convert = EA.postFromNetBy classify (\_ value -> convert (post value))
    classify :: HatBase CountUnit -> Maybe Int
    classify (_ :< Yen) = Just 1
    classify _          = Just 2
    post :: Double -> Alg Double (HatBase CountUnit)
    post value = (value .@ Not :< Amount) .+ ((value + 1) .@ Not :< Amount)
    readResult = orderedTerms id (const Nothing) . terms

-- | Check the reversed source terms and the raw or netted destination terms.
collapseLaw :: Property
collapseLaw = conjoin
    [ sameVia "collapseEntries" (readTerms . collapse) transferInput
    , readTerms (collapse transferInput) === expected (source ++ rawDestination)
    , sameVia "collapseNetEntries" (readTerms . collapseNet) transferInput
    , readTerms (collapseNet transferInput) === expected (source ++ [(Dollar, Not, 6)])
    ]
  where
    query          = [HatNot :< Yen]
    collapse       = AlgebraTransfer.collapseEntries query (const Dollar)
    collapseNet    = AlgebraTransfer.collapseNetEntries query (const Dollar)
    readTerms      = expected . terms
    expected       = orderedTerms id (const Nothing)
    source         = [(Yen, Hat, 5), (Yen, Hat, 3), (Yen, Not, 2)]
    rawDestination = [(Dollar, Not, 5), (Dollar, Not, 3), (Dollar, Hat, 2)]

-- | Preserve the constructor and ordered terms through the public binary codec.
binaryRoundTripLaw :: Property
binaryRoundTripLaw = conjoin
    [ sameVia "binary round trip" (readResult . roundTrip) transferInput
    , readResult (roundTrip transferInput) === readResult transferInput
    ]
  where
    roundTrip :: Alg Double (HatBase CountUnit) -> Alg Double (HatBase CountUnit)
    roundTrip = Binary.decode . Binary.encode
    readResult = observe castDoubleToWord64

-- | A one-term map carrying an explicit zero amount.
zeroMap :: Alg Double (HatBase CountUnit)
zeroMap = Internal.linerFromMap (HM.singleton Yen (Internal.NotOne 0))

-- | A one-term map carrying an explicitly noncanonical pair.
noncanonicalMap :: Alg Double (HatBase CountUnit)
noncanonicalMap = Internal.linerFromMap $
    HM.singleton Yen (Internal.PairSeq (Seq.singleton 7) Seq.empty)

-- | Add to a separate base so the supplied Yen pair stays untouched.
addDollar :: Alg Double (HatBase CountUnit) -> Alg Double (HatBase CountUnit)
addDollar x = x .+ (1 .@ Not :< Dollar)

-- | Exercise both exceptional maps through operations that can preserve or normalize them.
exceptionalCases :: [(String, Alg Double (HatBase CountUnit))]
exceptionalCases = concatMap operations [("zero-map", zeroMap), ("pair-seq-map", noncanonicalMap)]
  where
    y = 8 .@ Not :< Yen .+ 9 .@ Hat :< Dollar
    operations (label, x) =
        [ (label, x)
        , (label ++ "/add-left", x .+ y)
        , (label ++ "/add-right", y .+ x)
        , (label ++ "/filter", EA.filter (const True) x)
        , (label ++ "/proj", EA.proj [HatNot :< Yen] x)
        , (label ++ "/bar", bar x)
        ]

-- | Confirm that both exceptional inputs exercise a composite with one stored term.
exceptionalMapLaw :: Property
exceptionalMapLaw = conjoin
    [ shape zeroMap === (2, 2)
    , listedTerms castDoubleToWord64 [zeroMap] === [(Yen, Not, 0)]
    , shape noncanonicalMap === (2, 2)
    , listedTerms castDoubleToWord64 [noncanonicalMap] === [(Yen, Hat, castDoubleToWord64 7)]
    , counterexample "Eq distinguishes the untouched Yen pair constructors" $
        (addDollar noncanonicalMap == addDollar canonicalMap) === False
    ]
  where
    canonicalMap = Internal.linerFromMap (HM.singleton Yen (Internal.HatOne 7))

-- | Read two distinct NaN payloads from the same side before and after addition.
nanPayloadLaw :: Property
nanPayloadLaw = conjoin
    [ yenBits ledger === payloads
    , yenBits (addDollar ledger) === payloads
    ]
  where
    payloads = [0x7ff8000000000042, 0x7ff8000000000099]
    notSide  = Seq.fromList (map castWord64ToDouble payloads)
    ledger   = Internal.linerFromMap (HM.singleton Yen (Internal.PairSeq Seq.empty notSide))
    yenBits :: Alg Double (HatBase CountUnit) -> [Word64]
    yenBits x = [castDoubleToWord64 v | (Yen, Not, v) <- terms x]

-- | Record term and norm bits for raw inputs, and the shape and terms of their transforms.
renderInvalid :: (String, Alg Double (HatBase CountUnit)) -> String
renderInvalid (label, x) = unlines
    [ label
    , "  terms " ++ show (orderedTerms castDoubleToWord64 (const Nothing) (terms x))
    , "  norm exact " ++ show (castDoubleToWord64 (norm x))
    , "  bar " ++ show (readResult (bar x))
    , "  filter " ++ show (readResult (EA.filter (const True) x))
    , "  proj " ++ show (readResult (EA.proj [HatNot :< Yen] x))
    ]
  where
    readResult = observe castDoubleToWord64

-- | One sales account shared by two sums and their surrounding terms.
type SaleLedger = Alg Double SimHatBase2

-- | Keep the two parties and currency fixed when moving a balance.
accountPart :: AccountTitles -> (AccountTitles, Int, Int, CountUnit)
accountPart title = (title, 1, 2, Yen)

-- | Construct a row on the shared account through the checked constructor.
salePosting :: (Hat, Double) -> SaleLedger
salePosting (side, amount) = amount .@ side :< accountPart Sales

-- | Two sales entries whose Not values add to ten.
firstRows :: [(Hat, Double)]
firstRows  = [(Not, 8), (Not, 2)]

-- | A reversal of seven on the same sales account.
secondRows :: [(Hat, Double)]
secondRows = [(Hat, 6), (Hat, 1)]

-- | The entry added before either sum.
beforeRows :: (Hat, Double)
beforeRows = (Not, 4)

-- | The entry appended after both sums.
afterRows :: (Hat, Double)
afterRows = (Not, 3)

-- | Put the opposite sides of the same account in separate sums.
middleSales :: SaleLedger
middleSales = EA.sigma firstRows salePosting .+ EA.sigma secondRows salePosting

-- | Surround two bulk sums with individually added terms.
splitSales :: SaleLedger
splitSales = (salePosting beforeRows .+ middleSales) .+ salePosting afterRows

-- | Construct the same terms in the same order using one sum.
flatSales :: SaleLedger
flatSales = EA.sigma ([beforeRows] ++ firstRows ++ secondRows ++ [afterRows]) salePosting

-- | Keep the scalar sequence visible even for a one-term readout.
foldedSales :: SaleLedger -> [(SimHatBase2, Double)]
foldedSales = reverse . EA.foldEntries (\xs v b -> (b, v) : xs) []

-- Keep encounter order within each full base, including its side.
groupByHatBase :: Ord b => [(b, v)] -> M.Map b [v]
groupByHatBase = M.map reverse . M.fromListWith (++) . map (\(b, v) -> (b, [v]))

-- | Attach the full sales base to a hand-calculated side sequence.
salesSide :: Hat -> [Double] -> [(SimHatBase2, Double)]
salesSide side = map (\v -> (side :< accountPart Sales, v))

-- | Compare each traversal with the order implied by its own contract.
splitOrderLaw :: Property
splitOrderLaw = conjoin
    [ counterexample "Pair sides" $ terms splitSales ===
        [(accountPart Sales, side, v) | (side :< _, v) <- forward]
    , counterexample "foldEntries" $
        groupByHatBase (foldedSales splitSales) === groupByHatBase forward
    , counterexample "toList" $ map foldedSales (EA.toList splitSales) === map (: []) forward
    , counterexample "binary" $ Binary.encode splitSales === wire
    , counterexample "show" $ show splitSales === intercalate " .+ "
        [showValue v ++ ":@" ++ show b | (b, v) <- sorted]
    ]
  where
    -- Each side retains the order in which its terms were added.
    forward = salesSide Hat [6, 1] ++ salesSide Not [4, 8, 2, 3]
    -- Show sorts by complete base, then value (both Hat terms come first).
    sorted = salesSide Hat [1, 6] ++ salesSide Not [2, 3, 4, 8]
    -- Map tag, key count, key, then each side's Int length and its scalars.
    -- Encode only the primitives here, independently of both Alg and Pair.
    wire = mconcat
        [ Binary.encode (2 :: Int), Binary.encode (1 :: Int), Binary.encode (accountPart Sales)
        , Binary.encode (2 :: Int), foldMap Binary.encode ([6, 1] :: [Double])
        , Binary.encode (4 :: Int), foldMap Binary.encode ([4, 8, 2, 3] :: [Double])
        ]

-- | Check net and gross amounts before and after the two outer entries.
splitAmountsLaw :: Property
splitAmountsLaw = conjoin
    [ amounts middleSales 3 17   -- Not 10 and Hat 7.
    , amounts splitSales 10 24   -- Another 4 + 3 on Not.
    ]
  where
    amounts x net gross = conjoin
        [ EA.projNetNorm [HatNot :< sales] x === net
        , norm x === gross
        , EA.balanceBy [Not :< sales] [Hat :< sales] x === net
        , EA.balanceMapBy Just x === M.singleton sales net
        , foldedSales (bar x) === salesSide Not [net]
        ]
    sales = accountPart Sales

-- | Retain each note and merge their entries in the documented note order.
splitJournalLaw :: Property
splitJournalLaw = conjoin
    [ groupByHatBase (foldedSales (Journal.toAlg journal)) ===
        groupByHatBase (salesSide Hat [6, 1] ++ salesSide Not [4, 8, 2, 3])
    , norm journal === 24
    , HM.map (map foldedSales . EA.toList) (Journal.toMap journal) === HM.fromList
        [ (first, map (: []) (salesSide Not [4, 8, 2]))
        , (second, map (: []) (salesSide Hat [6, 1] ++ salesSide Not [3]))
        ]
    ]
  where
    -- Equal hashes force toAlg to visit note 1 before note 2 by Ord.
    first = FixtureId 1
    second = FixtureId 2
    journal = (salePosting beforeRows Journal..| first)
           .+ (Journal.sigmaOn second secondRows salePosting
               .+ Journal.sigmaOn first firstRows salePosting)
           .+ (salePosting afterRows Journal..| second)

-- | Compare each construction with the same hand-calculated accounting entries.
splitAccountingLaw :: Transfer.TransferTable SimHatBase2 -> Property
splitAccountingLaw table = conjoin
    [ counterexample label $ conjoin
        [ fmap (HM.map readTerms . Journal.toMap)
            (Transfer.transferEntriesBy id table (x Journal..| note))
              === Right (HM.singleton note (byBase transferEntries))
        , case Closing.closingEntries x of
            Left failure -> counterexample (show failure) False
            Right entries -> conjoin
                [ readTerms entries === byBase closingEntries
                , readTerms (bar (x .+ entries)) === byBase [earnings]
                ]
        ]
    | (label, x) <- [("separate sums", splitSales), ("one sum", flatSales)]
    ]
  where
    note = "period" :: String
    byBase = orderedTerms id (const Nothing)
    readTerms = byBase . terms
    -- Not 17 less Hat 7 leaves 10. Sales and retained earnings have a
    -- credit home side. Deposits have a debit home side.
    offset = (accountPart Sales, Hat, 10)
    earnings = (accountPart RetainedEarnings, Not, 10)
    transferEntries = [offset, (accountPart Deposits, Hat, 10)]
    closingEntries = [offset, earnings]

-- | Inject an invalid value directly to exercise the accounting error path.
-- Both groupings contain the same offending term on an otherwise valid base.
splitInvalidLaw :: Transfer.TransferTable SimHatBase2 -> Property
splitInvalidLaw table = conjoin
    [ counterexample label $ conjoin
        [ fmap Journal.toMap (Transfer.transferEntriesBy id table (x Journal..| note))
            === Left (Transfer.TransferFailed note (Transfer.InvalidPosting source NegativeValue))
        , case Closing.closingEntries x of
            Left (Closing.ClosingTransferError (AlgebraTransfer.NonFiniteBalance b)) ->
                b === source
            result -> counterexample ("unexpected closing result " ++ show result) False
        ]
    | (label, x) <- [("separate sums", split), ("one sum", flat)]
    ]
  where
    note = "period" :: String
    source = Not :< accountPart Sales
    invalid = Internal.Single (-1) (Hat :< accountPart Sales)
    left = map salePosting firstRows
    right = invalid : map salePosting secondRows
    split = salePosting beforeRows .+ (EA.sigma left id .+ EA.sigma right id)
         .+ salePosting afterRows
    flat = EA.sigma ([salePosting beforeRows] ++ left ++ right ++ [salePosting afterRows]) id

-- | Check zero removal, singleton shape and invalid sides during construction.
splitBoundaryLaw :: Property
splitBoundaryLaw = conjoin
    [ case one of
        value :@ basis -> (value, basis) === (8, Not :< accountPart Sales)
        other -> counterexample ("expected one term, got " ++ show other) False
    , case none of
        Zero -> property True
        other -> counterexample ("expected Zero, got " ++ show other) False
    , rejectsHatNot (EA.sigma [(Not, 8), (HatNot, 0)] salePosting)
    , rejectsHatNot (EA.sigma [(HatNot, 3)] salePosting)
    ]
  where
    -- A zero in a partially populated row is omitted; an all-zero row
    -- contributes nothing, even when another sum and both outer terms are empty.
    row values = EA.sigma values salePosting
    sparse values = salePosting (Not, 0)
                 .+ EA.sigma [values, [(Not, 0)]] row
                 .+ row [(Hat, 0)]
                 .+ salePosting (Hat, 0)
    one = sparse [(Hat, 0), (Not, 8)]
    none = sparse [(Not, 0)]

-- | Evaluation must reach the public constructor's side check, including at zero.
rejectsHatNot :: Alg v b -> Property
rejectsHatNot x = QC.ioProperty $ do
    result <- try (evaluate x)
    pure $ case result of
        Left (err :: ErrorCall) -> counterexample (displayException err) $
            "HatNot" `isInfixOf` displayException err
        Right _ -> counterexample "accepted HatNot in a posting" False

-- | Equal decimal amounts keep the scale supplied for each term.
splitDecimalLaw :: Property
splitDecimalLaw = conjoin
    [ coarse === fine
    , property (Binary.encode coarse /= Binary.encode fine)
    , map (show . EA._val) (EA.toList ledger) === ["1.00", "1.0", "1.000", "1.00"]
    , map (show . EA._val) (EA.toASCList ledger) === ["1.00", "1.000", "1.0", "1.00"]
    , termsByByte === [(Yen, Not, Binary.encode v) | v <- [fine, coarse, finer, fine]]
    ]
  where
    coarse = MoneyDecimal (Decimal 1 10)
    fine = MoneyDecimal (Decimal 2 100)
    finer = MoneyDecimal (Decimal 3 1000)
    post = (.@ Not :< Yen)
    -- Both callback rows contain equal numbers with different encodings.
    ledger = EA.sigma [(fine, coarse)] row .+ EA.sigma [(finer, fine)] row
    row (a, b) = post a .+ post b
    termsByByte = [(k, h, Binary.encode v) | (k, h, v) <- terms ledger]

-- | A row shape lists, in term order, the side and the component positions
-- that change with the row parameter. The list length gives the term count.
varyingShapeLaw :: Property
varyingShapeLaw = conjoin
    [ signatures ===
        [ [(Not, [2])]
        , [(Not, [3])]
        , [(Hat, [2]), (Not, [3])]
        ]
    , Set.size (Set.fromList signatures) === 3
    , constructionLaw id (Just . show) (Sigma rows)
    ]
  where
    owner i = Term 2 (Not :< (Sales, i, 1, Yen))
    party i = Term 3 (Not :< (Sales, 1, i, Yen))
    pair i = Add (Term 4 (Hat :< (Sales, i, 1, Yen))) (party i)
    builders :: [Int -> Construction Double SimHatBase2]
    builders = [owner, party, pair]
    rows = [build i | i <- [1, 2], build <- builders]
    signatures = [zipWith position (reference (build 1)) (reference (build 2))
                 | build <- builders]
    position ((a, o, p, u), h, _) ((a', o', p', u'), _, _) =
        (h, [i | (i, True) <- zip [1 :: Int ..] [a /= a', o /= o', p /= p', u /= u']])

-- | The first component can collide and the second can have equivalent spellings.
type LabelledBase = HatBase (Wild FixtureId, Wild CaseInsensitive)

-- | Generate sparse and repeated keys, including rejected wildcard sides.
genLabelledRows :: Gen [(Double, LabelledBase)]
genLabelledRows = do
    count <- elements [0, 1, 2, 5, 6]
    rows <- vectorOf count $ do
        side <- genSide
        number <- elements [1, 2]
        name <- elements ["Cash", "CASH"]
        value <- chooseInt (0, 4)
        pure (fromIntegral value, side :< (Exactly (FixtureId number),
                                           Exactly (CaseInsensitive name)))
    frequency
        [ (5, pure rows)
        , (1, do
            value <- elements [0, 2]
            pure (rows ++ [(value, HatNot :< (Wild, Wild))]))
        ]

-- | Measure input classes before comparing the generated construction with its terms.
labelledRowsLaw :: Property
labelledRowsLaw = QC.checkCoverage $ forAll genLabelledRows $ \rows ->
    let invalid = any ((== HatNot) . hat . snd) rows
        keys = [base b | (v, b) <- rows, v /= 0]
        pairs = [(p, q) | p <- keys, q <- keys]
        collision (p, q) = p /= q && hashWithSalt 0 p == hashWithSalt 0 q
        alias (p, q) = p == q && show p /= show q
        count = length keys
        tag = min 2 count
        (left, right) = splitAt (length rows `div` 2) rows
        batch = Sigma . map (uncurry Term)
        expression = Add (batch left) (batch right)
        ledger = interpret expression
    in QC.cover 8 (not invalid && any collision pairs) "distinct keys with one hash"
     $ QC.cover 5 (not invalid && any alias pairs) "equal keys with different labels"
     $ QC.cover 15 (any ((== 0) . fst) rows) "zero value"
     $ QC.cover 8 invalid "HatNot rejected"
     $ QC.cover 12 (not invalid && count == 0) "Zero"
     $ QC.cover 10 (not invalid && count == 1) "one term"
     $ QC.cover 25 (not invalid && count >= 2) "multiple terms"
     $ case invalid of
        True -> rejectsHatNot ledger
        False -> conjoin
            [ shape ledger === (tag, tag)
            , constructionLaw id (const Nothing) expression
            ]

-- | Both input notes exist. Swapping them violates the fixed-target rule.
-- Otherwise they share one target and the exact difference determines the entries.
transferCoverageLaw :: Transfer.TransferTable SimHatBase2 -> Property
transferCoverageLaw table = QC.checkCoverage $
    forAll inputs $ \(notValue, hatValue, swap) ->
        let first = FixtureId 1
            second = FixtureId 2
            target = FixtureId 3
            targetOf n
                | not swap   = target
                | n == first = second
                | otherwise  = first
            noteSum n side value = Journal.sigmaOn n [value] (\v -> salePosting (side, v))
            journal = noteSum first Not (fromIntegral notValue)
                   .+ noteSum second Hat (fromIntegral hatValue)
            net = toRational notValue - toRational hatValue
            side | net > 0   = Hat
                 | otherwise = Not
            entries = [(accountPart title, side, fromRational (abs net))
                      | title <- [Sales, Deposits]]
            expected
                | swap     = Left (Transfer.TransferNoteMoves first second)
                | net == 0 = Right HM.empty
                | otherwise = Right (HM.singleton target (byBase entries))
            actual = fmap (HM.map (byBase . terms) . Journal.toMap)
                   $ Transfer.transferEntriesBy targetOf table journal
        in QC.cover 30 (not swap && net /= 0) "Right with entries"
         $ QC.cover 20 swap "Left (moving target)"
         $ actual === expected
  where
    byBase = orderedTerms id (const Nothing)
    inputs = (,,) <$> chooseInt (1, 8) <*> chooseInt (1, 8)
                  <*> frequency [(2, pure False), (1, pure True)]

-- | The shared quickProp harness hides successful coverage tables.
checkWithCoverage :: String -> Property -> IO ()
checkWithCoverage label law = do
    result <- QC.quickCheckResult law
    assertEqual ("RepresentationLawSpec " ++ label) True (QC.isSuccess result)

-- | Standalone golden entries use displays and binary encodings for unambiguous bases.
goldenRows :: [String]
goldenRows =
    [ renderGolden label castDoubleToWord64 entry
    | (label, entry) <- normalCases ++ exceptionalCases
    ]
    ++ [ renderGolden "hash-collision" castDoubleToWord64 (interpret collisionExpression)
       , renderGolden "journal-colliding-notes" castDoubleToWord64 journalFromNotes
       , renderGolden "decimal-scales" show decimalLedger
       , renderGolden "money-double" moneyDoubleBits moneyLedger
       , "decBy " ++ show (M.toAscList (EA.decBy (Just . hat) keyLedger))
       , "balanceMapBy " ++ show (M.toAscList (M.map castDoubleToWord64
                                                  (EA.balanceMapBy Just keyLedger)))
       , "netPairMapBy " ++ show (M.toAscList (M.map pairBits (EA.netPairMapBy Just keyLedger)))
       ]
    ++ map renderInvalid (invalidInputs id)
    ++ [ renderGolden label castDoubleToWord64 entry
       | (label, entry) <-
            [ ("pair-seq-map/add-disjoint", addDollar noncanonicalMap)
            , ("zero-map/sigma", EA.sigma [zeroMap] id)
            , ("zero-map/mconcat", mconcat [zeroMap, y])
            , ("zero-map/unionsMerge", EA.unionsMerge [y, zeroMap])
            ]
       ]
  where
    pairBits (a, b) = (castDoubleToWord64 a, castDoubleToWord64 b)
    keyLedger = interpret (Sigma children)
    children = [first, second, third]
    first  = Term 1 (Not :< Yen)
    second = Term 2 (Hat :< Dollar)
    third  = Term 3 (Not :< Yen)
    x = interpret first
    y = interpret second
    z = interpret third
    normalCases =
        [ ("empty", Zero)
        , ("zero-term", interpret (Term 0 (Hat :< Yen)))
        , ("singleton", x)
        , ("add-left", (x .+ y) .+ z)
        , ("add-right", x .+ (y .+ z))
        , ("append", x <> y <> z)
        , ("sigma", keyLedger)
        , ("mconcat", mconcat [x, y, z])
        , ("fromList", EA.fromList [x, y, z])
        , ("unionsMerge", EA.unionsMerge [x, y, z])
        , ("sigma2When", interpret (SigmaWhen [[Just first, Nothing, Just second]
                                           , [Nothing, Just third]]))
        , ("sigmaFromMap", interpret (SigmaMap (zip [2, 1, 1] children)))
        , ("journal-sigmaOn", interpret (JournalSum children))
        , ("equal-sides", 3 .@ Not :< Yen .+ 3 .@ Hat :< Yen)
        , ("same-side-sequence", EA.sigma [1, 2, 3, 4] (.@ Not :< Yen))
        , ("rounded-versus-sequential", EA.sigma [2 ** 53, 1, 1] (.@ Not :< Yen))
        ]
    decimalLedger = interpret (Add
        (Term (MoneyDecimal (Decimal 1 10)) (Not :< Yen))
        (Term (MoneyDecimal (Decimal 2 100)) (Not :< Yen)))
    moneyLedger = EA.sigma [0.125, 0.25, 0.5] ((.@ Not :< Yen) . MoneyDouble)
    journalFromNotes = Journal.toAlg $
        (3 .@ Not :< Yen Journal..| FixtureId 2)
        Journal..+ (1 .@ Not :< Yen Journal..| FixtureId 1)

-- | Record both presentation and the exact stored values for one labeled algebra.
renderGolden :: (HatVal v, Binary.Binary v, WireBase b, Show a)
             => String
             -> (v -> a)
             -> Alg v b
             -> String
renderGolden label value x = unlines
    [ label
    , "  show " ++ show x
    , "  binary " ++ concatMap hexByte (Bytes.unpack (Binary.encode x))
    , "  bases " ++ show (EA.bases x)
    , "  toList " ++ show (EA.toList x)
    , "  norm " ++ show (norm x)
    , "  norm exact " ++ show (value (norm x))
    , "  bar " ++ show (bar x)
    , "  terms " ++ show (orderedTerms value (const Nothing) (terms x))
    ]
  where
    hexByte byte
        | byte < 16 = '0' : showHex byte ""
        | otherwise = showHex byte ""

-- | Regenerate only when explicitly requested.
checkGolden :: IO ()
checkGolden = do
    regen <- lookupEnv "EA_REGEN_GOLDEN"
    case regen of
        Just "1" -> TextIO.writeFile path rendered
        _ -> do
            stored <- TextIO.readFile path
            assertEqual "RepresentationLawSpec golden observations" stored rendered
  where
    path = "test/fixtures/representation-laws/observations.txt"
    rendered = Text.pack (unlines goldenRows)
