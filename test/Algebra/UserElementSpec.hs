{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wall #-}

-- | Check 'Element' instances that a client defines for compound types.
-- They overlap the library's instances for tuples and hat bases, so they need a module of
-- their own. Each must compile with the constraints written here, and a query must follow the
-- client's substitution rule. "Algebra.ElementSpec" covers the other types.
module Algebra.UserElementSpec (runTests) where

import Data.Typeable (Typeable)
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra ( BaseClass
                               , CountUnit(..)
                               , Element(..)
                               , Hashable(hashWithSalt)
                               , Hat(..)
                               , HatBase((:<))
                               , bar
                               , fromList
                               , projNetNorm
                               , (.+)
                               , (.@)
                               )
import ExchangeAlgebra.Algebra.Element (Wild(..), matchesQuery)
import Support (assertEqual)

-- * Client types

-- | A component without an 'Element' instance. Only the tuples have one.
data Cell
    = AnyCell
    | FirstCell
    | SecondCell
    deriving (Eq, Ord, Show, Generic, Enum, Bounded)

instance Hashable Cell

instance {-# OVERLAPPING #-} Element (Cell, Cell) where
    wildcard = (AnyCell, AnyCell)
    haveWildcard (a, b) = a == AnyCell || b == AnyCell
    ignoreWildcard (a, b) (c, d) = (fill a c, fill b d)
      where
        fill :: Cell -> Cell -> Cell
        fill before AnyCell = before
        fill _ after        = after

-- | The only component of a hat base with its own instance.
data Slot
    = AnySlot
    | OneSlot
    deriving (Eq, Ord, Show, Generic)

instance Hashable Slot

instance Element Slot where
    wildcard = AnySlot

instance BaseClass Slot

-- | Only the whole base is a wildcard. 'HatNot' beside a concrete slot is an ordinary value.
instance {-# OVERLAPPING #-} Element (HatBase Slot) where
    wildcard = HatNot :< AnySlot

-- | The content of a container, and the component of two compound types with derived instances.
data Tag
    = AnyTag
    | FirstTag
    | SecondTag
    deriving (Eq, Ord, Show, Generic, Enum, Bounded)

instance Hashable Tag

instance Element Tag where
    wildcard = AnyTag

instance BaseClass Tag

-- | Pairs that count as equal when the first tags are.
newtype ByFirst = ByFirst (Tag, Tag)
    deriving stock Show

instance Eq ByFirst where
    ByFirst (a, _) == ByFirst (b, _) = a == b

instance Ord ByFirst where
    compare (ByFirst (a, _)) (ByFirst (b, _)) = compare a b

instance Hashable ByFirst where
    hashWithSalt salt (ByFirst (a, _)) = hashWithSalt salt a

instance Element ByFirst where
    wildcard = ByFirst (AnyTag, AnyTag)
    haveWildcard (ByFirst (a, b)) = isWildcard a || isWildcard b
    ignoreWildcard (ByFirst (a, b)) (ByFirst (c, d)) =
        ByFirst (ignoreWildcard a c, ignoreWildcard b d)

-- | The methods come from 'ByFirst', but a match must use the equality of the pair itself.
deriving via ByFirst instance {-# OVERLAPPING #-} Element (Tag, Tag)

-- | Hat bases that count as equal when the sides are.
newtype BySide = BySide (HatBase Tag)
    deriving stock Show

instance Eq BySide where
    BySide (a :< _) == BySide (b :< _) = a == b

instance Ord BySide where
    compare (BySide (a :< _)) (BySide (b :< _)) = compare a b

instance Hashable BySide where
    hashWithSalt salt (BySide (a :< _)) = hashWithSalt salt a

instance Element BySide where
    wildcard = BySide (HatNot :< AnyTag)
    haveWildcard (BySide (a :< b)) = isWildcard a || isWildcard b
    ignoreWildcard (BySide (a :< b)) (BySide (c :< d)) =
        BySide (ignoreWildcard a c :< ignoreWildcard b d)

-- | The same for a hat base.
deriving via BySide instance {-# OVERLAPPING #-} Element (HatBase Tag)

-- | An identifier with a note that its equality ignores.
newtype Noted = Noted (Wild (Int, Int))
    deriving stock Show
    deriving newtype Element

identifier :: Noted -> Wild Int
identifier (Noted Wild)                 = Wild
identifier (Noted (Exactly (number, _))) = Exactly number

instance Eq Noted where
    a == b = identifier a == identifier b

instance Ord Noted where
    compare a b = compare (identifier a) (identifier b)

instance Hashable Noted where
    hashWithSalt salt = hashWithSalt salt . identifier

-- | The methods of the pair of plain components, with the equality of the noted pair.
newtype AsNoted = AsNoted (Wild (Int, Int), CountUnit)
    deriving stock Show
    deriving newtype Element
    deriving (Eq, Ord, Hashable) via (Noted, CountUnit)

-- | Both steps keep the equality, but the methods still come from other components.
deriving via AsNoted instance {-# OVERLAPPING #-} Element (Noted, CountUnit)

-- | A container with a value that stands for any content.
class Blank container where
    blank :: container Tag

-- | The head starts with a type variable, so it also unifies with a tuple type.
instance ( Blank container
         , Eq (container Tag)
         , Ord (container Tag)
         , Show (container Tag)
         , Hashable (container Tag)
         , Typeable container
         ) => Element (container Tag) where
    wildcard = blank

data Box content
    = Empty
    | Full content
    deriving (Eq, Ord, Show, Generic)

instance Hashable content => Hashable (Box content)

instance Blank Box where
    blank = Empty

-- * Checks

-- | Whether a query must select an entry.
type Selects a = a -> a -> Bool

-- | Compare matching with the expected selections for every pair of values.
check :: Element a => String -> Selects a -> [a] -> IO ()
check name selects values = do
    let pairs = [(query, entry) | query <- values, entry <- values]
        expected = [selects query entry | (query, entry) <- pairs]
    assertEqual (name ++ " coverage") True (or expected && not (and expected))
    assertEqual (name ++ " matching") expected
        [matchesQuery query entry | (query, entry) <- pairs]

-- | Query a balance of one held as a single term, as a netted result, and as two terms.
-- 'fromList' keeps the two terms in a hash map, and addition keeps them in a short vector.
checkLedger :: forall a. Element a => String -> Selects a -> [a] -> IO ()
checkLedger name selects values =
    assertEqual (name ++ " ledger")
        [replicate 4 (selected query entry) | query <- values, entry <- values]
        [balances query entry | query <- values, entry <- values]
  where
    selected :: a -> a -> Double
    selected query entry
        | selects query entry = 1
        | otherwise           = 0

    balances :: a -> a -> [Double]
    balances query stored =
        map (projNetNorm [Not :< (query, Yen)]) [1 .@ entry, bar listed, listed, half .+ half]
      where
        entry  = Not :< (stored, Yen)
        half   = 0.5 .@ entry
        listed = fromList [half, half]

-- | Run each client type alone, inside a pair, and in a ledger where it can be a component.
runTests :: IO ()
runTests = do
    check "client pair" selectsCells cells
    check "client pair in a tuple" (\(p, _) (e, _) -> selectsCells p e) [(c, Yen) | c <- cells]
    checkLedger "client pair" selectsCells cells
    check "client hat base" (selects (HatNot :< AnySlot))
        [side :< slot | side <- sides, slot <- [AnySlot, OneSlot]]
    check "derived pair" selectsTags tags
    checkLedger "derived pair" selectsTags tags
    check "derived hat base" (\(p :< q) (h :< e) -> selects HatNot p h && selects AnyTag q e)
        [side :< tag | side <- sides, tag <- [minBound ..]]
    -- The same number with another note, another number, a stored wildcard, and another unit.
    assertEqual "noted pair literal selections" [True, False, False, False]
        [ matchesQuery (Noted (Exactly (1, 9)), Yen) entry
        | entry <- [ (Noted (Exactly (1, 7)), Yen)
                   , (Noted (Exactly (2, 9)), Yen)
                   , (Noted Wild, Yen)
                   , (Noted (Exactly (1, 9)), CountUnit)
                   ]
        ]
    check "noted pair" selectsNoted noted
    checkLedger "noted pair" selectsNoted noted
    check "client container" (selects Empty) boxes
    check "client container in a tuple" (\(p, q) (e, f) -> selects Empty p e && selects Empty q f)
        [(a, b) | a <- boxes, b <- boxes]
    checkLedger "client container" (selects Empty) boxes
  where
    sides :: [Hat]
    sides = [Hat, Not, HatNot]

    cells :: [(Cell, Cell)]
    cells = [(a, b) | a <- [minBound ..], b <- [minBound ..]]

    tags :: [(Tag, Tag)]
    tags = [(a, b) | a <- [minBound ..], b <- [minBound ..]]

    noted :: [(Noted, CountUnit)]
    noted = [ (Noted number, unit)
            | number <- [Wild, Exactly (1, 7), Exactly (1, 9), Exactly (2, 7)]
            , unit <- [CountUnit, Yen]
            ]

    boxes :: [Box Tag]
    boxes = [Empty, Full FirstTag, Full SecondTag]

    -- The first argument is the value that stands for any other.
    selects :: Eq a => a -> Selects a
    selects anything query entry = query == anything || query == entry

    selectsCells :: Selects (Cell, Cell)
    selectsCells (p, q) (e, f) = selects AnyCell p e && selects AnyCell q f

    selectsTags :: Selects (Tag, Tag)
    selectsTags (p, q) (e, f) = selects AnyTag p e && selects AnyTag q f

    selectsNoted :: Selects (Noted, CountUnit)
    selectsNoted (p, q) (e, f) =
        selects Wild (identifier p) (identifier e) && selects CountUnit q f
