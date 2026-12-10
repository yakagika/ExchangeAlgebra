{-# LANGUAGE AllowAmbiguousTypes        #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DefaultSignatures          #-}
{-# LANGUAGE TypeApplications           #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE StrictData                 #-}
{-# LANGUAGE Strict                     #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE TypeFamilyDependencies     #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE ConstrainedClassMethods    #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE InstanceSigs               #-}
{-# LANGUAGE TypeSynonymInstances       #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE BangPatterns               #-}
{-# LANGUAGE PatternGuards              #-}
{-# LANGUAGE RankNTypes                 #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE PatternSynonyms            #-}
{-# LANGUAGE ViewPatterns               #-}
{-# LANGUAGE ExistentialQuantification  #-}

-- | Account classification and debit/credit operations for algebras and journals.
-- This Accounting layer uses generic Algebra and Journal representations and
-- supplies their accounting instances (Definitions 7-9). Start with the base
-- classes, then use the decomposition and account projection operations.
--
-- @
-- Question                         Operation
-- Read or change an account        getAccountTitle, setAccountTitle
-- Classify a posting               whatDiv, whatPIMO, whichSide
-- Select debit or credit entries   decL, decR
-- Check debit/credit totals        balance, diffRL
-- Select an account in an Alg      projByAccountTitle
-- @
--
-- Import "ExchangeAlgebra.Accounting.Account" for account titles and
-- classifications, and this module for accounting operations. For generic
-- operations, import "ExchangeAlgebra.Algebra.Core" and qualified
-- "ExchangeAlgebra.Journal.Core". Accounting classes and projections are
-- exported here, separately from the generic Algebra and Journal APIs.
module ExchangeAlgebra.Accounting.Exchange ( ExBaseClass(..)
                                           , StandardBase
                                           , AccountBase(..)
                                           , Exchange(..)
                                             -- * Construction by debit or credit side
                                           , hatForSide
                                           , postingForSide
                                           , journalForSides
                                             -- * Projections
                                           , projCredit
                                           , projDebit
                                           , projByAccountTitle
                                           , projCurrentAssets
                                           , projFixedAssets
                                           , projDeferredAssets
                                           , projCurrentLiability
                                           , projFixedLiability
                                           , projNonContraCreditEquity
                                           , projContraAssets
                                           , projContra
                                           ) where

import ExchangeAlgebra.Accounting.Account ( AccountTitles(..)
                                          , AccountDivision(..)
                                          , Side(..)
                                          , FixedCurrent(..)
                                          , PIMO(..)
                                          , AccountSpec(..)
                                          , AccountVocabulary(..)
                                          , defaultSide
                                          , switchSide
                                          , pimoFromDivision
                                          , pimoFlip
                                          )
import ExchangeAlgebra.Algebra.Base.Representation ( HatBaseClass(..)
                                                   , HatBase(..)
                                                   , Hat(..)
                                                   , customError
                                                   )
import ExchangeAlgebra.Algebra.Element.Representation ( Name
                                                      , Subject
                                                      , CountUnit
                                                      , Wild
                                                      , matchesQuery
                                                      )
import ExchangeAlgebra.Algebra.Core.Representation ( Alg(..)
                                                   , pattern (:@)
                                                   , _val
                                                   , _hatBase
                                                   , Redundant(..)
                                                   , (.@)
                                                   , filter
                                                   )
import qualified ExchangeAlgebra.Algebra.Core.Representation as EA
    ( Alg(..)
    , _hatBase
    , filter
    , foldEntries
    , foldPairs
    , Pair(..)
    )
import ExchangeAlgebra.Algebra.Value.Class
    ( HatVal(..)
    , Tolerance(..)
    , isErrorValue
    , relativeTolerance
    , validateTolerance
    )
import qualified Data.Foldable as Foldable
import ExchangeAlgebra.Algebra.Value (MoneyDouble, MoneyDecimal)
import ExchangeAlgebra.Journal.Core.Representation (Journal, Note, map, toAlg)
import Data.Kind (Type)
import Data.Time (Day, TimeOfDay)
import qualified GHC.Generics as G
import GHC.TypeLits (ErrorMessage(..), TypeError)
import Prelude hiding (map, filter)

-- | Location of a direct field in the generic representation of a base.
data FieldPath
    = Missing
    | Here
    | GoLeft FieldPath
    | GoRight FieldPath
    | Multiple

-- | Combine the results from the two sides of a product.
type family Combine left right where
    Combine 'Missing 'Missing = 'Missing
    Combine 'Multiple right   = 'Multiple
    Combine left 'Multiple    = 'Multiple
    Combine 'Missing right    = 'GoRight right
    Combine left 'Missing     = 'GoLeft left
    Combine left right        = 'Multiple

-- | Find direct fields of the requested type in a single-constructor base.
type family FindField title (representation :: Type -> Type) :: FieldPath where
    FindField title (G.K1 index title)   = 'Here
    FindField title (G.K1 index other)   = 'Missing
    FindField title (G.M1 index meta f)  = FindField title f
    FindField title (left G.:*: right)   = Combine (FindField title left) (FindField title right)
    FindField title representation      = 'Missing

-- | Require one field and report the base and title types in compile errors.
type family CheckField path key title where
    CheckField 'Missing key title =
        TypeError
            ( 'Text "No field of type " ':<>: 'ShowType title
              ':<>: 'Text " in key " ':<>: 'ShowType key
            )
    CheckField 'Multiple key title =
        TypeError
            ( 'Text "Multiple fields of type " ':<>: 'ShowType title
              ':<>: 'Text " in key " ':<>: 'ShowType key
            )
    CheckField path key title = path

-- | Follow the checked path, preserving the other fields on a write.
class ReadField (path :: FieldPath) title (representation :: Type -> Type) where
    readField :: representation parameter -> title
    writeField :: title -> representation parameter -> representation parameter

instance ReadField 'Here title (G.K1 index title) where
    readField (G.K1 value) = value
    writeField value ~_   = G.K1 value

instance ReadField path title f => ReadField path title (G.M1 index meta f) where
    readField (G.M1 value)         = readField @path value
    writeField title ~(G.M1 value) = G.M1 (writeField @path title value)

instance ReadField path title left => ReadField ('GoLeft path) title (left G.:*: right) where
    readField (left G.:*: _)           = readField @path left
    writeField title (left G.:*: right) = writeField @path title left G.:*: right

instance ReadField path title right => ReadField ('GoRight path) title (left G.:*: right) where
    readField (_ G.:*: right)           = readField @path right
    writeField title (left G.:*: right) = left G.:*: writeField @path title right

-- | Check whether the entire base is already the title.
type family IsSelf key title :: Bool where
    IsSelf title title = 'True
    IsSelf key title   = 'False

-- | Read and write the whole base or its unique direct title field.
class KeyTitle (self :: Bool) key title where
    readTitle :: key -> title
    writeTitle :: key -> title -> key

instance KeyTitle 'True title title where
    readTitle          = id
    writeTitle ~_ title = title

instance ( G.Generic key
         , path ~ CheckField (FindField title (G.Rep key)) key title
         , ReadField path title (G.Rep key)
         ) => KeyTitle 'False key title where
    readTitle = readField @path . G.from
    writeTitle key title = G.to (writeField @path title representation)
      where
        representation = G.from key

-- | BaseClass ⊃ HatBaseClass ⊃ ExBaseClass
--
-- Extended type class for bases that carry an account title.
-- Provides access to and modification of account titles, account divisions, PIMO classification,
-- credit/debit determination, and fixed/current classification.
--
-- * For a concrete title with a 'Not' or v'Hat' label, 'whichSide' must
--   return 'Debit' or 'Credit' (Definitions 7 and 8). Under 'Not' it returns
--   the home side determined by the base's 'whatDiv' and 'isContra'. Under
--   v'Hat' it returns the opposite side.
--
-- The default methods use the whole base when its type is 'TitleOf'. For a
-- tuple or single-constructor record, they use the unique direct field of
-- that type. Derive 'G.Generic' for a record to use these methods.
-- GHC reports @No field of type AccountTitles in key ...@ when the field is
-- missing and @Multiple fields of type AccountTitles in key ...@ when it
-- occurs more than once. You can also define both methods by hand.
--
-- With @FlexibleInstances@ and @TypeSynonymInstances@, declare an instance
-- for a tuple whose types already satisfy the base constraints.
--
-- > type AccountKey = (Name, CountUnit, AccountTitles, Subject, Wild Day)
-- > instance ExBaseClass (HatBase AccountKey)
--
-- For a record, also enable @DeriveGeneric@ and supply the base instances.
--
-- > data InventoryKey = InventoryKey
-- >     { item    :: Name
-- >     , account :: AccountTitles
-- >     , unit    :: CountUnit
-- >     } deriving (Eq, Ord, Show, Generic)
-- > instance Hashable InventoryKey
-- > instance Element InventoryKey where
-- >     wildcard = InventoryKey wildcard wildcard wildcard
-- > instance BaseClass InventoryKey
-- > instance ExBaseClass (HatBase InventoryKey)
--
-- For a custom vocabulary @ShopTitle@, enable @TypeFamilies@ and set the
-- associated type. @ShopTitle@ must have an 'AccountVocabulary' instance.
--
-- > instance ExBaseClass (HatBase (Name, ShopTitle)) where
-- >     type TitleOf (HatBase (Name, ShopTitle)) = ShopTitle
--
-- == Laws of the default methods
--
-- For a fully defined base @b@ and a title @t@, the defaults satisfy the
-- following exact equalities, including for both the 'Not' and v'Hat' labels.
--
-- * @getAccountTitle (setAccountTitle b t) == t@
-- * @setAccountTitle b (getAccountTitle b) == b@
-- * @hat (setAccountTitle b t) == hat b@
--
-- Setting a title also preserves each field of the base outside the title field.
class (HatBaseClass a, AccountVocabulary (TitleOf a)) => ExBaseClass a where
    -- | Title type carried by this base. Existing instances default to 'AccountTitles'.
    type TitleOf a
    type TitleOf a = AccountTitles

    -- | Retrieve the account title from a base. Complexity: O(1)
    getAccountTitle :: a -> TitleOf a
    default getAccountTitle
        :: KeyTitle (IsSelf (BasePart a) (TitleOf a)) (BasePart a) (TitleOf a)
        => a -> TitleOf a
    getAccountTitle basis = readTitle @(IsSelf (BasePart a) (TitleOf a)) (base basis)

    -- | Change the account title of a base. Complexity: O(1)
    setAccountTitle :: a -> TitleOf a -> a
    default setAccountTitle
        :: KeyTitle (IsSelf (BasePart a) (TitleOf a)) (BasePart a) (TitleOf a)
        => a -> TitleOf a -> a
    setAccountTitle basis title =
        merge (hat basis) (writeTitle @(IsSelf (BasePart a) (TitleOf a)) (base basis) title)

    -- | Account title setter operator. An alias for @setAccountTitle@. Complexity: O(1)
    {-# INLINE (.~) #-}
    (.~) :: a -> TitleOf a -> a
    (.~) = setAccountTitle

    -- | Retrieve the account division (Assets/Equity/Liability/Cost/Revenue). Complexity: O(1)
    {-# INLINE whatDiv #-}
    whatDiv     :: a -> AccountDivision
    whatDiv = vocabDivision . getAccountTitle

    -- | Whether the account is a contra account (評価勘定等): its home side
    -- and PIMO direction are the reverse of its division's defaults.
    -- The default reads the contra flag from the account vocabulary.
    -- Contract: @isContra b == (homeSide of b \/= defaultSide (whatDiv b))@.
    -- Complexity: O(1)
    {-# INLINE isContra #-}
    isContra    :: a -> Bool
    isContra = vocabContra . getAccountTitle

    -- | Retrieve the PIMO direction (PS/IN/MS/OUT; see 'PIMO' for the
    -- original semantics). Derived from the division via 'pimoFromDivision',
    -- flipped by 'pimoFlip' for contra accounts — e.g. a contra asset is MS
    -- (minus stock), which is what makes the standard allowance entry
    -- OUT ⇔ MS legal under Proposition 5.3.8. Complexity: O(1)
    {-# INLINE whatPIMO #-}
    whatPIMO    :: a -> PIMO
    whatPIMO x
        | isContra x = pimoFlip (pimoFromDivision (whatDiv x))
        | otherwise  = pimoFromDivision (whatDiv x)

    -- | Determine whether a base belongs to the Credit or Debit side.
    -- The home side is 'defaultSide' of the division, reversed for contra
    -- accounts ('isContra'). Takes the Hat/Not reversal into account: an
    -- account sits on its home side under 'Not' and on the opposite side
    -- under v'Hat'. A 'HatNot' (wildcard) label is rejected with an error —
    -- same policy as 'isHat': stored postings are always Hat\/Not, so a
    -- wildcard here means a query-side value leaked into a posting-side
    -- computation (this function previously treated 'HatNot' silently as
    -- v'Hat'). Complexity: O(1)
    {-# INLINE whichSide #-}
    whichSide   :: a -> Side
    whichSide x =
        let side0 = defaultSide (whatDiv x)
            side  = if isContra x then switchSide side0 else side0
        in case hat x of
            Not    -> side
            Hat    -> switchSide side
            HatNot -> customError "whichSide: called on a HatNot (wildcard) base"

    -- | Retrieve the fixed/current classification.
    -- Returns Current, Fixed, or Other based on the account title.
    --
    -- Complexity: O(1)
    {-# INLINE fixedCurrent #-}
    fixedCurrent :: a -> FixedCurrent
    fixedCurrent b = maybe Other asFixedCurrent (vocabSpec (getAccountTitle b))


-- | A base whose titles belong to the built-in account registry.
type StandardBase b = (ExBaseClass b, TitleOf b ~ AccountTitles)

-- | Type class for determining correspondences between account divisions.
-- Tests whether two account divisions form a pair in double-entry bookkeeping
-- (e.g., Assets <=> Liability).
--
-- Complexity: O(1)
class AccountBase a where
    -- | Test whether two account divisions are in a corresponding relationship.
    (<=>) :: a -> a -> Bool

-- | Derived from the PIMO relation via 'pimoFromDivision', matching
-- Proposition 5.3.8 (Deguchi 2004). BREAKING (0.5.0.0): the previous
-- hand-enumerated instance omitted the pairs required by PS ⇔ IN and
-- OUT ⇔ IN — @Assets \<=\> Revenue@ (e.g. a cash sale) and
-- @Cost \<=\> Revenue@ are now 'True'. This division-level relation cannot
-- see contra reversal; exchange checks on bases must go through 'whatPIMO'.
instance AccountBase AccountDivision where
    a <=> b = pimoFromDivision a <=> pimoFromDivision b

instance AccountBase PIMO where
    PS  <=> IN   = True
    IN  <=> PS   = True
    PS  <=> MS   = True
    MS  <=> PS   = True
    IN  <=> OUT  = True
    OUT <=> IN   = True
    MS  <=> OUT  = True
    OUT <=> MS   = True
    _   <=> _    = False


------------------------------------------------------------------
-- * Simple bases (can be extended as needed)
-- Tuples are used so that the same accessor functions can be shared.
-- This approach was chosen over the DuplicateRecordFields extension
-- because it has fewer restrictions and looks cleaner.
------------------------------------------------------------------

-- ** 1-element bases
-- *** Account title only (exchange algebra base)
instance ExBaseClass (HatBase AccountTitles)

-- *** Name only (redundant algebra base)
-- *** CountUnit only (redundant algebra base)
-- ***


-- ** 2-element bases

-- | Basic BaseClass with 2 elements

instance ExBaseClass (HatBase (AccountTitles, Name))

instance ExBaseClass (HatBase (CountUnit, AccountTitles))

-- ** 3-element bases
-- | Basic BaseClass with 3 elements
instance ExBaseClass (HatBase (AccountTitles, Name, CountUnit))

-- ** 4-element bases
-- | Basic BaseClass with 4 elements
instance ExBaseClass (HatBase (AccountTitles, Name, CountUnit, Subject))

-- ** Bases with wildcard-extended dates and times
--
-- Built-in bases with dates or times use @Wild Day@ and @Wild TimeOfDay@.
-- Wrap a date or time in @Exactly@ to store it
-- as an ordinary element, including 1858-11-17 and midnight.
--
-- @since 0.6.1.0

instance ExBaseClass (HatBase (AccountTitles, Wild Day))

instance ExBaseClass (HatBase (AccountTitles, Name, CountUnit, Subject, Wild Day))

instance ExBaseClass (HatBase (AccountTitles, Name, CountUnit, Subject, Wild Day, Wild TimeOfDay))

------------------------------------------------------------
-- ** Definition of Exchange Algebra
------------------------------------------------------------

-- | Type class for Exchange Algebra. In addition to Redundant Algebra, provides
-- the decomposition operators of Deguchi & Nakano (1986, Definition 2.16) and
-- balance checking. Following the original convention, __L = Left = Debit
-- (借方)__ and __R = Right = Credit (貸方)__: 'decL' extracts the debit side,
-- 'decR' the credit side. ('decP' \/ 'decM' split along the Hat\/Not label
-- instead of the debit\/credit side.)
class (Redundant a n b ) => Exchange a n b where
    -- | Extracts only the credit-side terms (R = Right = Credit, 貸方),
    -- i.e. those whose 'whichSide' is 'Credit'. Complexity: O(s)
    decR :: a n b -> a n b
    -- | Extracts only the debit-side terms (L = Left = Debit, 借方),
    -- i.e. those whose 'whichSide' is 'Debit'. Complexity: O(s)
    decL :: a n b -> a n b
    -- | Extracts only the terms whose base carries v'Hat' (the P-projection of the
    -- decomposition; @isHat@ holds). Complexity: O(s)
    decP :: a n b -> a n b
    -- | Extracts only the terms whose base carries 'Not' (the M-projection of the
    -- decomposition; @isHat@ does not hold). Complexity: O(s)
    decM :: a n b -> a n b
    -- | 'True' exactly when the exact debit sum equals the exact credit sum
    -- (compared before rounding, no tolerance). 'False' when a non-finite
    -- posting is present. (0.6.0.0: the 0.5.x check is 'balanceWithin'.)
    -- Complexity: O(s)
    balance :: a n b -> Bool
    -- | The exact debit-credit difference rounded once, with the winning side;
    -- @(Side, 0)@ only when the difference is exactly zero. (0.6.0.0: the 0.5.x
    -- result is 'diffRLWithin'.)
    -- Complexity: O(s)
    diffRL :: a n b -> (Side, n)
    -- | The 0.5.x 'balance': sequential side totals compared within the tolerance.
    -- Complexity: O(s)
    --
    -- Both tolerance fields must be non-negative. Zero and positive infinity
    -- are valid. A negative field or NaN raises an 'error', even for empty or
    -- single-term inputs.
    balanceWithin :: Tolerance n -> a n b -> Bool
    -- | The 0.5.x 'diffRL': sequential side totals, a zero difference within the tolerance.
    -- Complexity: O(s)
    --
    -- Both tolerance fields must be non-negative. Zero and positive infinity
    -- are valid. A negative field or NaN raises an 'error', even for empty or
    -- single-term inputs.
    diffRLWithin :: Tolerance n -> a n b -> (Side, n)


instance (HatVal n, ExBaseClass b) =>  Exchange Alg n b where
    {-# SPECIALIZE instance ExBaseClass b => Exchange Alg Double b #-}
    {-# SPECIALIZE instance ExBaseClass b => Exchange Alg MoneyDouble b #-}
    {-# SPECIALIZE instance ExBaseClass b => Exchange Alg MoneyDecimal b #-}
    -- | filter Credit side
    decR xs = filter (\x -> x /= Zero && (whichSide . _hatBase) x == Credit) xs

    -- | filter Debit side
    decL xs = filter (\x -> x /= Zero && (whichSide . _hatBase) x == Debit) xs

    -- | Keep the nonzero terms whose base carries v'Hat'.
    decP xs = filter (\x -> x /= Zero && (isHat . _hatBase ) x) xs

    -- | Keep the nonzero terms whose base carries 'Not'.
    decM xs = filter (\x -> x /= Zero && (not. isHat. _hatBase) x) xs

    -- | Compare the exact credit-minus-debit state before rounding.
    balance = (== Just EQ) . signAccum . accountState

    diffRL algebra = case signAccum state of
        Just EQ -> (Side, zeroValue)
        Just GT -> (Credit, roundAccum state)
        Just LT -> (Debit, roundAccum (negateAccum state))
        Nothing -> (Side, roundAccum state)
      where
        state = accountState algebra

    balanceWithin tolerance algebra =
        validateTolerance "balanceWithin" tolerance `seq`
            (Side == fst (diffRLWithin tolerance algebra))
    diffRLWithin tolerance algebra
        | () <- validateTolerance "diffRLWithin" tolerance
        , not (isErrorValue credit || isErrorValue debit)
            && abs (credit - debit) <= absTol tolerance
                + relativeTolerance tolerance (max (abs credit) (abs debit)) = (Side, zeroValue)
        | credit > debit = (Credit, credit - debit)
        | otherwise      = (Debit, debit - credit)
      where
        credit = sequentialNorm (decR algebra)
        debit  = sequentialNorm (decL algebra)
        sequentialNorm = EA.foldPairs collect 0
        collect :: HatVal v => v -> bp -> EA.Pair v -> v
        collect total _ (EA.HatOne value) = total + (0 + value) + 0
        collect total _ (EA.NotOne value) = total + 0 + (0 + value)
        collect total _ (EA.PairSeq hats nots) =
            total + Foldable.foldl' (+) 0 hats + Foldable.foldl' (+) 0 nots

-- | Exact credit minus debit, with structural Side contributing nothing.
accountState :: forall n b. (HatVal n, ExBaseClass b) => Alg n b -> Accum n
{-# INLINE accountState #-}
accountState = EA.foldPairs collect emptyAccum
  where
    collect :: Accum n -> BasePart b -> EA.Pair n -> Accum n
    collect total basePart pair = mergeAccum total $ case pair of
        EA.HatOne value -> mergeAccum
            (signed Hat (addAccum value emptyAccum)) (signed Not emptyAccum)
        EA.NotOne value -> mergeAccum
            (signed Hat emptyAccum) (signed Not (addAccum value emptyAccum))
        EA.PairSeq hats nots -> mergeAccum
            (signed Hat (Foldable.foldl' (flip addAccum) emptyAccum hats))
            (signed Not (Foldable.foldl' (flip addAccum) emptyAccum nots))
      where
        signed :: Hat -> Accum n -> Accum n
        signed side ~state = case whichSide (merge side basePart :: b) of
            Credit -> state
            Debit  -> negateAccum state
            Side   -> emptyAccum

-- * Construction by debit or credit side

-- | Choose 'Not' or v'Hat' to put a term on the requested side.
-- The base can include components besides the account title. The result is 'Not' when
-- @whichSide (Not :< key) == side@; otherwise it is v'Hat' (Definitions 7-9).
-- The wildcard v'Side' is compared by equality, just as in the input-conversion
-- helpers: it selects v'Hat' when the base with 'Not' has a concrete side.
-- It does not request a wildcard marker or guarantee a wildcard result.
--
-- >>> hatForSide Debit Cash
-- Not
-- >>> hatForSide Credit Sales
-- Not
hatForSide :: ExBaseClass (HatBase k) => Side -> k -> Hat
hatForSide side key
    | whichSide (Not :< key) == side = Not
    | otherwise                     = Hat

-- | Construct a term on the requested side while preserving every base component.
-- The amount must satisfy the non-negative, non-error value contract of '(.@)';
-- a violation raises that constructor's error. The marker is chosen by
-- 'hatForSide', including its treatment of the wildcard v'Side'.
--
-- >>> let posting = postingForSide Credit Cash 10 :: Alg Double (HatBase AccountTitles)
-- >>> whichSide (_hatBase posting) == Credit && _val posting == 10
-- True
-- >>> import qualified Data.Text as T
-- >>> import ExchangeAlgebra.Algebra.Element (CountUnit(..))
-- >>> let key = (Cash, T.pack "owner", Yen)
-- >>> type MultiBase = HatBase (AccountTitles, Name, CountUnit)
-- >>> let posting = postingForSide Credit key 10 :: Alg Double MultiBase
-- >>> _hatBase posting == Hat :< key && whichSide (_hatBase posting) == Credit
-- True
postingForSide :: (HatVal v, ExBaseClass (HatBase k))
               => Side
               -> k
               -> v
               -> Alg v (HatBase k)
postingForSide side key amount = amount .@ (hatForSide side key :< key)

-- | Combine triples of side, base without Hat\/Not, and amount with '(.+)'.
-- Every base component is preserved, and repeated terms on the same base
-- remain separate. The empty list gives the empty algebra. Debit/credit balance
-- is not enforced. Each triple has the value contract and wildcard-side behavior
-- of 'postingForSide'.
--
-- >>> import qualified ExchangeAlgebra.Algebra.Core as EA
-- >>> let entries = [(Debit, Cash, 10), (Debit, Cash, 20)]
-- >>> let journal = journalForSides entries :: Alg Double (HatBase AccountTitles)
-- >>> length (EA.toList journal) == 2 && norm journal == 30
-- True
journalForSides :: (HatVal v, ExBaseClass (HatBase k)) => [(Side, k, v)] -> Alg v (HatBase k)
journalForSides = foldr (\(side, key, amount) acc -> postingForSide side key amount .+ acc) mempty

-- * Projections

------------------------------------------------------------------
-- | Projects only the credit-side terms. For 'Alg' this coincides with the
-- 'Exchange' class method 'decR' (R = Right = Credit, 貸方); the top-level name
-- makes the selected side explicit at call sites. (An earlier doc sentence
-- restricting this to non-'Enum' bases referred to long-removed 'Enum'-based
-- class defaults and no longer applies.)
--

-- Complexity: O(s) (s is the total number of scalar entries)
projCredit :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projCredit = filter (\x -> (whichSide . _hatBase) x == Credit)

-- | Projects only the debit-side terms. For 'Alg' this coincides with the
-- 'Exchange' class method 'decL' (L = Left = Debit, 借方); the top-level name
-- makes the selected side explicit at call sites. (An earlier doc sentence
-- restricting this to non-'Enum' bases referred to long-removed 'Enum'-based
-- class defaults and no longer applies.)
--
-- Complexity: O(s) (s is the total number of scalar entries)
projDebit :: (HatVal n, ExBaseClass b)  => Alg n b -> Alg n b
projDebit = filter (\x -> (whichSide . _hatBase) x == Debit)

-- | Projects only the terms matching the specified account title.
--
-- The match is one-way, as in 'ExchangeAlgebra.Algebra.Core.proj': a wildcard query
-- title selects every term, while a concrete title does not select a term
-- whose ledger title is the wildcard.
--
-- Complexity: O(s) (s is the total number of scalar entries)
projByAccountTitle :: (HatVal n, ExBaseClass b) => TitleOf b -> Alg n b -> Alg n b
projByAccountTitle at alg = filter (f at) alg
    where
        f :: (HatVal n,ExBaseClass b) => TitleOf b -> Alg n b -> Bool
        f _ Zero = False
        f t x    = matchesQuery t ((getAccountTitle ._hatBase) x)
-- | Projects only current assets.
-- Extracts asset items classified as current from the debit side.
--
-- Selection predicate (over every scalar entry @x@ of the input, on the debit side):
-- @whatDiv (_hatBase x) == Assets && fixedCurrent (_hatBase x) == Current && not (isContra (_hatBase x))@.
-- Contra accounts are excluded. The result keeps only the debit-side terms
-- of these accounts, so its 'norm' is their debit-side total. Before 'bar',
-- a cash record with 100 received and 40 paid has a debit-side norm of 100
-- and a cash balance of 60.
-- For balances, use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances',
-- which nets both sides of each account title. See 'projContraAssets' for
-- the selection of contra accounts (Definition 7 amendment).
--
-- Complexity: O(s) (s is the total number of scalar entries)
projCurrentAssets :: ( HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projCurrentAssets  = (filter (\x -> (fixedCurrent . _hatBase) x == Current))
                   . (filter (\x -> (whatDiv . _hatBase) x      == Assets))
                   . (filter (not . isContra . _hatBase))
                   . projDebit

-- | Projects only fixed assets.
-- Extracts asset items classified as fixed from the debit side.
--
-- Selection predicate (over every scalar entry @x@ of the input, on the debit side):
-- @whatDiv (_hatBase x) == Assets && fixedCurrent (_hatBase x) == Fixed && not (isContra (_hatBase x))@.
-- Contra accounts are excluded. The result keeps only the debit-side terms
-- of these accounts, so its 'norm' is their debit-side total. Before 'bar',
-- an equipment record with 100 acquired and 40 disposed of
-- has a debit-side norm of 100 and an equipment balance of 60.
-- For balances, use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances',
-- which nets both sides of each account title. See 'projContraAssets' for
-- the selection of contra accounts (Definition 7 amendment).
--
-- Complexity: O(s) (s is the total number of scalar entries)
projFixedAssets :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projFixedAssets = (filter (\x -> (fixedCurrent . _hatBase) x == Fixed))
                . (filter (\x -> (whatDiv . _hatBase) x      == Assets))
                . (filter (not . isContra . _hatBase))
                . projDebit

-- | Projects only deferred assets.
-- Tax-specific deferred assets are presented under "investments and other assets" with appropriate items such as long-term prepaid expenses.
--
-- Selection predicate (over every scalar entry @x@ of the input, on the debit side):
-- @whatDiv (_hatBase x) == Assets && fixedCurrent (_hatBase x) == Other && not (isContra (_hatBase x))@.
-- Contra accounts are excluded. The result keeps only the debit-side terms
-- of these accounts, so its 'norm' is their debit-side total. Before 'bar',
-- a deferred asset record with 100 recognized and 40 amortized
-- has a debit-side norm of 100 and a deferred asset balance of 60.
-- For balances, use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances',
-- which nets both sides of each account title. See 'projContraAssets' for
-- the selection of contra accounts (Definition 7 amendment).
--
-- Complexity: O(s) (s is the total number of scalar entries)
projDeferredAssets :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projDeferredAssets  = (filter (\x -> (fixedCurrent . _hatBase) x == Other))
                    . (filter (\x -> (whatDiv . _hatBase) x      == Assets))
                    . (filter (not . isContra . _hatBase))
                    . projDebit

-- | Projects only current liabilities.
-- Extracts liability items classified as current from the credit side.
--
-- Selection predicate (over every scalar entry @x@ of the input, on the credit side):
-- @whatDiv (_hatBase x) == Liability && fixedCurrent (_hatBase x) == Current && not (isContra (_hatBase x))@.
-- Contra accounts are excluded. The result keeps only the credit-side terms
-- of these accounts, so its 'norm' is their credit-side total. Before 'bar',
-- a short-term loan record with 100 borrowed and 40 repaid has a credit-side
-- norm of 100 and a loan balance of 60.
-- For balances, use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances',
-- which nets both sides of each account title. See 'projContraAssets' for
-- the selection of contra accounts (Definition 7 amendment).
--
-- Complexity: O(s) (s is the total number of scalar entries)
projCurrentLiability :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projCurrentLiability  = (filter (\x -> (fixedCurrent . _hatBase) x == Current))
                      . (filter (\x -> (whatDiv . _hatBase) x      == Liability))
                      . (filter (not . isContra . _hatBase))
                      . projCredit

-- | Projects only fixed liabilities.
-- Extracts liability items classified as fixed from the credit side.
--
-- Selection predicate (over every scalar entry @x@ of the input, on the credit side):
-- @whatDiv (_hatBase x) == Liability && fixedCurrent (_hatBase x) == Fixed && not (isContra (_hatBase x))@.
-- Contra accounts are excluded. The result keeps only the credit-side terms
-- of these accounts, so its 'norm' is their credit-side total. Before 'bar',
-- a long-term loan record with 100 borrowed and 40 repaid has a credit-side
-- norm of 100 and a loan balance of 60.
-- For balances, use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances',
-- which nets both sides of each account title. See 'projContraAssets' for
-- the selection of contra accounts (Definition 7 amendment).
--
-- Complexity: O(s) (s is the total number of scalar entries)
projFixedLiability :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projFixedLiability  = (filter (\x -> (fixedCurrent . _hatBase) x == Fixed))
                    . (filter (\x -> (whatDiv . _hatBase) x      == Liability))
                    . (filter (not . isContra . _hatBase))
                    . projCredit

-- | Selects credit-side terms from all non-contra equity accounts, including
-- 'CapitalStock' and 'RetainedEarnings'.
--
-- Selection predicate (over every scalar entry @x@ of the input, on the credit side):
-- @whatDiv (_hatBase x) == Equity && not (isContra (_hatBase x))@.
-- Contra accounts are excluded. The result keeps only the credit-side terms
-- of these accounts, so its 'norm' is their credit-side total. Before 'bar',
-- a capital stock record with 100 issued and 40 redeemed
-- has a credit-side norm of 100 and a capital stock balance of 60.
-- For balances, use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances',
-- which nets both sides of each account title. See 'projContraAssets' for
-- the selection of contra accounts (Definition 7 amendment).
--
-- Complexity: O(s) (s is the total number of scalar entries)
--
-- >>> type Test = Alg Double (HatBase AccountTitles)
-- >>> x = 100.@Not:<CapitalStock .+ 30.@Not:<Cash .+ 20.@Not:<RetainedEarnings :: Test
-- >>> norm (projNonContraCreditEquity x)
-- 120.0
projNonContraCreditEquity :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projNonContraCreditEquity  = (filter (\x -> (whatDiv . _hatBase) x == Equity))
                  . (filter (not . isContra . _hatBase))
                  . projCredit

-- | Projects both the v'Hat' and 'Not' terms of contra accounts in the
-- 'Assets' division (@whatDiv == Assets && isContra@).
--
-- Use 'ExchangeAlgebra.Accounting.TrialBalance.accountBalances' on the
-- ledger to obtain balances for ordinary asset and contra-asset accounts.
-- It nets both sides of each account title. Net asset presentation deducts
-- applicable contra balances from the corresponding ordinary asset balances.
-- Use 'projContra' to select contra accounts across all divisions.
--
-- Complexity: O(s) (s is the total number of scalar entries)
--
-- >>> type Test = Alg Double (HatBase AccountTitles)
-- >>> x = 100.@Not:<AllowanceForDoubtfulAccounts .+ 20.@Hat:<AllowanceForDoubtfulAccounts .+ 30.@Not:<Cash .+ 10.@Hat:<Cash :: Test
-- >>> projContraAssets x
-- 20.00:@Hat:<AllowanceForDoubtfulAccounts .+ 100.00:@Not:<AllowanceForDoubtfulAccounts
projContraAssets :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projContraAssets = filter
    (\x -> (whatDiv . _hatBase) x == Assets && (isContra . _hatBase) x)

-- | Projects ALL contra entries regardless of division — the exact
-- complement, w.r.t. contra-ness, of the six division projections (which all
-- exclude contra accounts). Use this when the chart may contain contra
-- accounts outside the Assets division; @'projContraAssets' = filter by
-- Assets ∘ projContra@.
--
-- Complexity: O(s) (s is the total number of scalar entries)
projContra :: (HatVal n, ExBaseClass b) => Alg n b -> Alg n b
projContra = filter (isContra . _hatBase)


instance (Note n, HatVal v, ExBaseClass b) => Exchange (Journal n) v b where
    balanceWithin tolerance = balanceWithin tolerance . toAlg
    diffRLWithin tolerance = diffRLWithin tolerance . toAlg
    decR js = map (EA.filter (\x -> x /= EA.Zero && (whichSide . EA._hatBase) x == Credit)) js
    decL xs = map (EA.filter (\x -> x /= EA.Zero && (whichSide . EA._hatBase) x == Debit)) xs
    decP xs = map (EA.filter (\x -> x /= EA.Zero && (isHat . EA._hatBase) x)) xs
    decM xs = map (EA.filter (\x -> x /= EA.Zero && (not . isHat . EA._hatBase) x)) xs

    balance = balance . toAlg
    diffRL = diffRL . toAlg
