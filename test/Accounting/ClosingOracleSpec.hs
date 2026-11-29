{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Compare closing entries with the original posting-by-posting fold.
module Accounting.ClosingOracleSpec (runTests) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set
import ExchangeAlgebra.Accounting.Account
import ExchangeAlgebra.Accounting.Closing
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Algebra hiding (filter, map)
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import ExchangeAlgebra.Algebra.Transfer (TransferApplyError(..), TransferRule)
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import Support (assertEqual, genSide, genUnit)
import System.Exit (exitFailure)
import Test.QuickCheck hiding (collect)
import Transfer.EntriesOracleSpec (TestBase, genAmount, observe, ownerId)

-- | Copied from Accounting.Closing at 0fdcae5, lines 277-331.
-- The private closingPairBy helper (lines 438-446) is inlined below.
referenceClosingEntries :: forall v b. (HatVal v, ExBaseClass b)
                        => Alg v b -> Either (ClosingError v b) (Alg v b)
referenceClosingEntries ledger = case closingTargetViolation target of
    Just violation -> Left (InvalidClosingTarget target violation)
    Nothing -> either (Left . ClosingTransferError) Right
        (Map.foldlWithKey' close (Right Zero) (foldEntries collect Map.empty ledger))
  where
    target :: TitleOf b
    target = closingTarget

    collect :: Map b (Bool, Accum v, Accum v) -> v -> b
            -> Map b (Bool, Accum v, Accum v)
    collect balances value source = case (hat source, closingSide (getAccountTitle source)) of
        (Hat, Just _) -> Map.insertWith addTotals (toNot source)
            (isErrorValue value, addAccum value emptyAccum, emptyAccum) balances
        (Not, Just _) -> Map.insertWith addTotals source
            (isErrorValue value, emptyAccum, addAccum value emptyAccum) balances
        _ -> balances

    addTotals :: (Bool, Accum v, Accum v) -> (Bool, Accum v, Accum v)
              -> (Bool, Accum v, Accum v)
    addTotals (invalid, hatValue, notValue) (failed, hatTotal, notTotal) =
        (invalid || failed, mergeAccum hatValue hatTotal, mergeAccum notValue notTotal)

    close :: Either (TransferApplyError v b) (Alg v b)
          -> b
          -> (Bool, Accum v, Accum v)
          -> Either (TransferApplyError v b) (Alg v b)
    close result source (invalid, hatTotal, notTotal) = do
        entries   <- result
        additions <- netEntries source invalid (mergeAccum notTotal (negateAccum hatTotal))
        pure (entries .+ additions)

    netEntries :: b -> Bool -> Accum v -> Either (TransferApplyError v b) (Alg v b)
    netEntries source invalid amount
        | invalid = Left (NonFiniteBalance source)
        | otherwise = case signAccum amount of
            Just EQ -> Right Zero
            Just LT -> splitPairs source (toHat source) (negateAccum amount)
            Just GT -> splitPairs source source amount
            Nothing -> Left (NonFiniteBalance source)

    splitPairs :: b -> b -> Accum v -> Either (TransferApplyError v b) (Alg v b)
    splitPairs source balanceBase amount = case splitAccum amount of
        Nothing -> Left (NonFiniteBalance source)
        Just values -> case closingSide (getAccountTitle balanceBase) of
            Nothing   -> Right Zero
            Just side -> Right $ mconcat
                [ (value .@ revHat balanceBase)
                  .+ (value .@ setAccountTitle (targetSide side balanceBase) target)
                | value <- values ]

    targetSide :: ClosingSide -> b -> b
    targetSide side = case side of
        ClosingKeep -> id
        ClosingFlip -> revHat

-- | Compare raw entry order and all error payloads. ClosingError and
-- TransferApplyError expose their constructors but have no Eq instance.
observeResult :: (HatVal v, ExBaseClass b) => Either (ClosingError v b) (Alg v b)
              -> Either (Either (TitleOf b, ClosingTargetViolation)
                                 (Either b (TransferRule v b, String, b)))
                        (Alg v b, [(v, b, String)])
observeResult outcome = case outcome of
    Right entries -> Right (observe entries)
    Left (InvalidClosingTarget title why) -> Left (Left (title, why))
    Left (ClosingTransferError (NonFiniteBalance source)) -> Left (Right (Left source))
    -- NonFiniteResult is outside the closing API's outcomes. Its scalar
    -- representation allows diagnostics even if the value were NaN.
    Left (ClosingTransferError (NonFiniteResult rule value source)) ->
        Left (Right (Right (rule, show value, source)))

-- | Use distinct source balances that share the same output base as well as
-- arbitrary mixtures. The large ledger collides on every owner hash.
genLedger :: HatVal v => Gen (Alg v TestBase)
genLedger = frequency
    [ (4, pure Zero)
    , (4, genPosting)
    , (8, do
          i <- chooseInt (1, 1000)
          n <- fromInteger <$> chooseInteger (1, 1000)
          let sales = (Sales, ownerId i)
              costs = (SalesCost, ownerId i)
              cancelled = (InterestEarned, Wild)
          fromList <$> shuffle
              [ n .@ Hat :< sales, 2 .@ Hat :< sales
              , n .@ Not :< sales, 5 .@ Not :< sales
              , 4 .@ Hat :< costs, 2 .@ Not :< costs
              , n .@ Hat :< cancelled, n .@ Not :< cancelled
              , n .@ Not :< (Cash, ownerId i)
              , n .@ Not :< (RetainedEarnings, ownerId i)
              ])
    , (2, do
          value <- genAmount
          offset <- chooseInt (0, 1000)
          pure (fromList [value .@ Not :< (Sales, ownerId i) | i <- [offset + 1 .. offset + 200]]))
    , (6, do
          count <- chooseInt (2, 30)
          fromList <$> vectorOf count genPosting)
    ]
  where
    genPosting = do
        value <- genAmount
        side <- elements [Hat, Not]
        title <- elements [Sales, InterestEarned, SalesCost, SalesRebates, Cash, RetainedEarnings]
        owner <- elements [Wild, ownerId 1, ownerId 2, ownerId 3]
        pure (value .@ side :< (title, owner))

-- | Raw singleton values test cases that the public posting constructor rejects.
genEdgeLedger :: HatVal v => [v] -> Gen (Alg v TestBase)
genEdgeLedger specials = do
    i <- chooseInt (1, 1000)
    side <- elements [Hat, Not]
    let source = (Sales, ownerId i)
        other = (Sales, ownerId (i + 1))
        cash = (Cash, ownerId i)
    frequency
        [ (1, pure (Internal.Single 0 (Hat :< source)))
        , (1, pure (Internal.Single 0 (Not :< source)))
        , (1, pure (Internal.Single 0 (HatNot :< source)))
        , (2, do
              value <- genAmount
              pure (Internal.Single value (HatNot :< source)))
        , (3, do
              value <- elements ((-1) : specials)
              pure (Internal.Single value (side :< source)))
        , (4, do
              value <- elements ((-1) : specials)
              fromList <$> shuffle
                  [ Internal.Single value (Not :< other)
                  , Internal.Single (-2) (Hat :< source)
                  , 4 .@ Not :< cash
                  ])
        ]

genDoubleLedger :: Gen (Alg Double TestBase)
genDoubleLedger = frequency
    [ (24, genLedger)
    , (12, genEdgeLedger [0/0, 1/0])
    , (4, do
          i <- chooseInt (1, 1000)
          side <- elements [Hat, Not]
          let source = side :< (Sales, ownerId i)
          pure (9007199254740992 .@ source .+ 1 .@ source))
    , (3, do
          i <- chooseInt (1, 1000)
          let source = Not :< (Sales, ownerId i)
          pure (1e308 .@ source .+ 1e308 .@ source))
    ]

showLedger :: (HatVal v, HatBaseClass b) => Alg v b -> String
showLedger (Internal.Single value posting) = "Single " ++ show (value, posting)
showLedger ledger = show (reverse (foldEntries (\xs value posting -> (value, posting) : xs) [] ledger))

-- | Inspect both the raw constructor (for zero) and the actual grouped
-- postings. Coverage is derived from the ledger, including its invalid data.
propLedger :: forall v. HatVal v
           => ([[(Hat, v)]] -> [Accum v] -> Property -> Property)
           -> Gen (Alg v TestBase) -> Property
propLedger coverValueCases ledgers = checkCoverage $
    forAllShow ledgers showLedger $ \ledger ->
    let groups = foldEntries group Map.empty ledger
        group acc value posting = Map.insertWith (++) (base posting) [(hat posting, value)] acc
        keys = Map.keys groups
        values = [value | postings <- Map.elems groups, (_, value) <- postings]
        expected = referenceClosingEntries ledger
        singleSide = case ledger of
            Internal.Single value posting -> Just (value, hat posting)
            _ -> Nothing
        zeroSingle h = singleSide == Just (0, h)
        validSingle = maybe False (\(v, h) -> v > 0 && not (isErrorValue v) && h /= HatNot) singleSide
        eligible (title, _) = isJust (closingSide title)
        mixed = any eligible keys && any (not . eligible) keys
        invalid = any (isErrorValue . snd)
        invalidBases = Map.keys (Map.filter invalid groups)
        invalidMixed = not (null invalidBases) && any (not . eligible) keys
        multipleOnBothSides postings =
            all (\side -> length (filter ((== side) . fst) postings) >= 2) [Hat, Not]
        exactNets = map net (Map.elems (Map.filterWithKey
            (\key postings -> eligible key && not (invalid postings)
                && any ((/= HatNot) . fst) postings) groups))
        net postings = mergeAccum (sideSum Not) (negateAccum (sideSum Hat))
          where
            sideSum side = foldl' (flip addAccum) emptyAccum [x | (h, x) <- postings, h == side]
        baseChecks = observeResult (closingEntries ledger) === observeResult expected
    in cover 30 (either (const False) (not . isZero) expected) "Right with terms"
     $ cover 5 (isLeft expected) "Left"
     $ cover 3 (case ledger of { Zero -> True; _ -> False }) "empty ledger"
     $ cover 5 validSingle "valid Single"
     $ cover 8 mixed "closing and non-closing titles"
     $ cover 8 (any multipleOnBothSides (Map.elems groups)) "multiple postings on both sides"
     $ cover 8 (any ((== Just GT) . signAccum) exactNets) "positive net"
     $ cover 8 (any ((== Just LT) . signAccum) exactNets) "negative net"
     $ cover 8 (any ((== Just EQ) . signAccum) exactNets) "zero net"
     $ cover 8 (any haveWildcard keys) "wildcard component"
     $ cover 2 (length keys >= 200) "200+ bases"
     $ cover 8 (any ((== RetainedEarnings) . fst) keys) "existing closing target"
     $ cover 8 (Set.size (Set.fromList (map hash keys)) < length keys) "hash collision"
     $ cover 1 (zeroSingle Hat) "zero Single Hat"
     $ cover 1 (zeroSingle Not) "zero Single Not"
     $ cover 1 (zeroSingle HatNot) "zero Single HatNot"
     $ cover 2 (maybe False (\(v, h) -> v /= 0 && h == HatNot) singleSide) "nonzero Single HatNot"
     $ cover 5 (any (< 0) values) "negative posting"
     $ cover 5 (length (filter eligible invalidBases) >= 2) "multiple invalid closing bases"
     $ cover 5 invalidMixed "invalid and non-closing bases"
     $ coverValueCases (Map.elems groups) exactNets baseChecks

coverDoubleBalances :: [[(Hat, Double)]] -> [Accum Double] -> Property -> Property
coverDoubleBalances groups nets =
      cover 2 (any isNaN values) "NaN"
    . cover 2 (elem (1/0) values) "+infinity"
    . cover 4 (any splitNeeded nets) "balance split into multiple values"
    . cover 3 (any overflows groups) "finite side sum overflows Double"
  where
    values = concatMap (map snd) groups
    overflows terms = all (\(_, v) -> not (isNaN v || isInfinite v)) terms
                   && any (isInfinite . roundedSum) [Hat, Not]
      where
        roundedSum side = fromRational (sum [toRational v | (h, v) <- terms, h == side]) :: Double
    splitNeeded amount = case signAccum amount of
        Just LT -> multiple (splitAccum (negateAccum amount))
        Just GT -> multiple (splitAccum amount)
        _       -> False
    multiple = maybe False ((>= 2) . length)

-- | The closing vocabulary from api-samples/ClosingTarget.hs. That module
-- is a standalone Main, so use its closing-relevant definitions here.
data ShopTitle = Std AccountTitles | OwnersCapital
    deriving (Eq, Ord, Show, Generic)

instance Hashable ShopTitle
instance Element ShopTitle where
    wildcard = Std AccountTitle
instance BaseClass ShopTitle

instance AccountVocabulary ShopTitle where
    vocabSpec (Std title) = accountSpec title
    vocabSpec OwnersCapital = accountSpec RetainedEarnings
    closingTarget = OwnersCapital

instance ExBaseClass (HatBase ShopTitle) where
    type TitleOf (HatBase ShopTitle) = ShopTitle
    getAccountTitle (_ :< title) = title
    setAccountTitle (direction :< _) title = direction :< title

-- | The base class permits account lookup to depend on the posting's side.
-- On the Not side the two swaps are their own inverses in the setter.
instance ExBaseClass (HatBase (ShopTitle, CountUnit)) where
    type TitleOf (HatBase (ShopTitle, CountUnit)) = ShopTitle
    getAccountTitle (direction :< (title, _)) = sideTitle direction title
    setAccountTitle (direction :< (_, unit)) title = direction :< (sideTitle direction title, unit)

sideTitle :: Hat -> ShopTitle -> ShopTitle
sideTitle Not (Std Sales) = Std Cash
sideTitle Not (Std Cash) = Std Sales
sideTitle Not (Std Purchases) = Std InterestEarned
sideTitle Not (Std InterestEarned) = Std Purchases
sideTitle _ title = title

type SideBase = HatBase (ShopTitle, CountUnit)

genSideLedger :: HatVal v => Gen (Alg v SideBase)
genSideLedger = frequency
    [ (1, do part <- genPart
             side <- genSide
             term part side)
    , (4, do count <- chooseInt (1, 4)
             parts <- vectorOf count genPart
             terms <- concat <$> mapM (\part -> mapM (term part) [Hat, Not]) parts
             fromList <$> shuffle terms)
    ]
  where
    genPart = (,) <$> elements (map Std [Sales, Cash, Purchases, InterestEarned, SalesCost])
                  <*> genUnit
    term part side = frequency
        [ (8, (.@ (side :< part)) <$> genAmount)
        , (1, pure (Internal.Single (-1) (side :< part)))
        ]

propSideTitles :: HatVal v => Gen (Alg v SideBase) -> Property
propSideTitles ledgers = checkCoverage $ forAllShow ledgers showLedger $ \ledger ->
    let occupied = foldEntries (\seen _ posting -> Set.insert posting seen) Set.empty ledger
        titles = [(getAccountTitle h, getAccountTitle (toNot h))
                 | h <- Set.toList occupied, hat h == Hat, Set.member (toNot h) occupied]
        eligible = isJust . closingSide
        expected = referenceClosingEntries ledger
    in cover 15 (any (\(h, n) -> eligible h /= eligible n) titles) "one eligible side"
     $ cover 15 (any (\(h, n) -> h /= n && eligible h && eligible n) titles) "different eligible titles"
     $ cover 8 (any (uncurry (==)) titles) "same title on both sides"
     $ cover 20 (either (const False) (not . isZero) expected) "Right with terms"
     $ cover 8 (isLeft expected) "Left"
     $ cover 20 (Set.size (Set.map base occupied) >= 2) "two or more base parts"
     $ cover 8 (case ledger of { Internal.Single _ _ -> True; _ -> False }) "Single"
     $ observeResult (closingEntries ledger) === observeResult expected

-- | The sample's deliberately invalid vocabulary chooses a revenue account
-- as the closing target.
newtype MisclosedTitle = Misclosed AccountTitles
    deriving (Eq, Ord, Show, Generic)

instance Hashable MisclosedTitle
instance Element MisclosedTitle where
    wildcard = Misclosed AccountTitle
instance BaseClass MisclosedTitle

instance AccountVocabulary MisclosedTitle where
    vocabSpec (Misclosed title) = accountSpec title
    closingTarget = Misclosed Sales

instance ExBaseClass (HatBase MisclosedTitle) where
    type TitleOf (HatBase MisclosedTitle) = MisclosedTitle
    getAccountTitle (_ :< title) = title
    setAccountTitle (direction :< _) title = direction :< title

propShop :: Property
propShop = checkCoverage $
    forAll genShop $ \ledger ->
    let expected = referenceClosingEntries ledger
        hasTarget = foldEntries (\found _ posting -> found || getAccountTitle posting == OwnersCapital) False
    in cover 30 (either (const False) hasTarget expected) "Right with custom target"
     $ cover 10 (hasTarget ledger) "existing custom target"
     $ observeResult (closingEntries ledger) === observeResult expected
  where
    genShop :: Gen (Alg MoneyDecimal (HatBase ShopTitle))
    genShop = do
        count <- chooseInt (0, 12)
        fromList <$> vectorOf count (do
            amount <- genAmount
            side <- elements [Hat, Not]
            title <- elements [Std Sales, Std SalesCost, Std Cash, OwnersCapital]
            pure (amount .@ side :< title))

propBadTarget :: Property
propBadTarget = checkCoverage $
    forAllShow genBadTarget showLedger $ \ledger ->
    let expected = referenceClosingEntries ledger
        invalid = foldEntries (\found value _ -> found || isErrorValue value) False ledger
        violation = closingTargetViolation (closingTarget :: MisclosedTitle)
    in cover 20 (isJust violation && isZero ledger) "invalid target on empty ledger"
     $ cover 20 (isJust violation && invalid) "invalid target on invalid ledger"
     $ observeResult (closingEntries ledger) === observeResult expected
  where
    genBadTarget :: Gen (Alg Double (HatBase MisclosedTitle))
    genBadTarget = oneof
        [ pure Zero
        , do
            value <- genAmount
            pure (value .@ Not :< Misclosed Sales)
        , do
            value <- elements [-1, 0/0, 1/0]
            pure (Internal.Single value (Not :< Misclosed Sales))
        ]

testExamples :: IO ()
testExamples = do
    let sales = (Sales, ownerId 1)
        costs = (SalesCost, ownerId 1)
        cash = (Cash, ownerId 1)
        target = (RetainedEarnings, ownerId 1)
        other = (Sales, ownerId 2)
        check name ledger wanted =
            assertEqual ("closing oracle " ++ name)
                (observeResult (wanted :: Either (ClosingError Double TestBase) (Alg Double TestBase)))
                (observeResult (closingEntries ledger))
    check "positive net" (7 .@ Not :< sales .+ 2 .@ Hat :< sales)
        (Right (5 .@ Hat :< sales .+ 5 .@ Not :< target))
    check "negative net flips closing side" (7 .@ Hat :< costs .+ 2 .@ Not :< costs)
        (Right (5 .@ Not :< costs .+ 5 .@ Not :< target))
    check "zero net" (7 .@ Hat :< sales .+ 7 .@ Not :< sales) (Right Zero)
    check "nonzero HatNot Single" (Internal.Single 7 (HatNot :< sales)) (Right Zero)
    check "least invalid base despite hash collision"
        (Internal.Single (1/0) (Not :< other) .+ Internal.Single (-1) (Hat :< sales))
        (Left (ClosingTransferError (NonFiniteBalance (Not :< sales))))
    check "non-closing title is ignored even with an invalid amount"
        (Internal.Single (-1) (Not :< cash) .+ 3 .@ Not :< sales)
        (Right (3 .@ Hat :< sales .+ 3 .@ Not :< target))
    check "multiple postings on one base give one closing pair"
        (fromList [8 .@ Not :< sales, 3 .@ Not :< sales, 2 .@ Hat :< sales, 1 .@ Hat :< sales])
        (Right (8 .@ Hat :< sales .+ 8 .@ Not :< target))
    check "exact split keeps both amounts in order"
        (9007199254740992 .@ Not :< sales .+ 1 .@ Not :< sales)
        (Right (fromList [9007199254740992 .@ Hat :< sales, 9007199254740992 .@ Not :< target,
                          1 .@ Hat :< sales, 1 .@ Not :< target]))
    check "finite negative values cannot cancel the error"
        (Internal.Single (-1) (Not :< sales) .+ Internal.Single (-1) (Hat :< sales))
        (Left (ClosingTransferError (NonFiniteBalance (Not :< sales))))
    check "finite sum exceeds Double range" (1e308 .@ Not :< sales .+ 1e308 .@ Not :< sales)
        (Left (ClosingTransferError (NonFiniteBalance (Not :< sales))))
    let shopLedger = (7 .@ Not :< Std Sales .+ 2 .@ Not :< OwnersCapital)
            :: Alg MoneyDecimal (HatBase ShopTitle)
        shopEntries = 7 .@ Hat :< Std Sales .+ 7 .@ Not :< OwnersCapital
        rejectedTarget :: Either (ClosingError Double (HatBase MisclosedTitle)) (Alg Double (HatBase MisclosedTitle))
        rejectedTarget = Left (InvalidClosingTarget (Misclosed Sales) (ClosingTargetNotEquity Revenue))
        badLedger = Internal.Single (1/0) (Not :< Misclosed Sales) :: Alg Double (HatBase MisclosedTitle)
    assertEqual "closing oracle uses owner's capital as the target"
        (observeResult (Right shopEntries)) (observeResult (closingEntries shopLedger))
    assertEqual "closing oracle invalid target has priority on an empty ledger"
        (observeResult rejectedTarget) (observeResult (closingEntries (Zero `asTypeOf` badLedger)))
    assertEqual "closing oracle invalid target has priority over a posting error"
        (observeResult rejectedTarget) (observeResult (closingEntries badLedger))
    let samePart = (Std Sales, Yen)
        sideDependentLedger =
               7 .@ Hat :< samePart
            .+ Internal.Single (-1) (Not :< samePart) :: Alg Double (HatBase (ShopTitle, CountUnit))
        sideDependentEntries = 7 .@ Not :< samePart .+ 7 .@ Hat :< (OwnersCapital, Yen)
    assertEqual "closing oracle reads each side's own account title"
        (observeResult (Right sideDependentEntries)) (observeResult (closingEntries sideDependentLedger))
    assertEqual "closing oracle side-dependent account matches the original fold"
        (observeResult (referenceClosingEntries sideDependentLedger))
        (observeResult (closingEntries sideDependentLedger))
    let purchases = (Std Purchases, Yen)
        swappedLedger = 7 .@ Not :< purchases .+ 2 .@ Hat :< purchases :: Alg Double SideBase
        swappedEntries = 5 .@ Hat :< purchases .+ 5 .@ Not :< (OwnersCapital, Yen)
    assertEqual "closing oracle closes the Not-side interest revenue to capital"
        (observeResult (Right swappedEntries)) (observeResult (closingEntries swappedLedger))

runTests :: IO ()
runTests = do
    run "side-dependent titles, Double" (propSideTitles (genSideLedger :: Gen (Alg Double SideBase)))
    run "side-dependent titles, MoneyDecimal" (propSideTitles (genSideLedger :: Gen (Alg MoneyDecimal SideBase)))
    testExamples
    run "Double" (propLedger coverDoubleBalances genDoubleLedger)
    run "MoneyDecimal" (propLedger (\_ _ -> id)
        (frequency [(24, genLedger), (12, genEdgeLedger [])] :: Gen (Alg MoneyDecimal TestBase)))
    run "shop vocabulary" propShop
    run "invalid closing target" propBadTarget
    putStrLn "[PASS] closing entries oracle"
  where
    run name p = do
        putStrLn ("[LAW] closing entries oracle: " ++ name)
        result <- quickCheckResult p
        unless (isSuccess result) exitFailure
