{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# OPTIONS_GHC -Wall #-}

-- | Compare public algebra and journal queries with a scan over the stored pairs.
-- The scan retains the representative of each equality class and the order of
-- both sides. 'runTests' checks fixed counterexamples and generated ledgers.
module Algebra.QueryOracleSpec (runTests) where

import Control.Monad (forM_, unless)
import Data.Binary (Binary, encode)
import qualified Data.Foldable as F
import qualified Data.HashMap.Strict as H
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Sequence as S
import qualified Data.Set as Set
import Test.QuickCheck hiding (label, collect, labels, total)

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import qualified ExchangeAlgebra.Accounting.Adjustment as A
import ExchangeAlgebra.Algebra hiding (filter, map)
import qualified ExchangeAlgebra.Algebra.Internal as I
import qualified ExchangeAlgebra.Algebra.Transfer as T
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import qualified ExchangeAlgebra.Journal as J
import qualified ExchangeAlgebra.Algebra.Stream as AStream
import qualified ExchangeAlgebra.Journal.Stream as JStream
import Support (assertEqual)

-- | 714b2bf, Algebra/Core/Representation.hs:754-780,806-815,1823-1939.
-- Scanning in the original map's left-fold order visits precisely the old
-- ascending IDs. Missing entry coordinates fail only concrete query axes.
scan :: (HatVal v, HatBaseClass b) => [b] -> Alg v b -> Alg v b
scan [] _ = Zero
scan _ Zero = Zero
scan qs one@(_ :@ b)
    | any (\q -> ignoreWildcard b q == b) qs = one
    | otherwise = Zero
scan qs (I.Liner { I._realg = entries }) =
    rebuild (L.foldl' (\out q -> H.unionWith unionSides out (select q)) H.empty qs)
  where
    select q
        | haveWildcard (base q) = H.foldlWithKey' (visit q) H.empty entries
        | otherwise = maybe H.empty (H.singleton (base q))
                    (H.lookup (base q) entries >>= sidePair (hat q))
    visit q out key pair
        | axesMatch (toElementKeys (base q)) (toElementKeys key)
        , ignoreWildcard key (base q) == key
        , Just kept <- sidePair (hat q) pair = H.insert key kept out
        | otherwise = out

-- Packed inputs have no stored pairs until they are converted.
scan qs packed = scan qs (I.unionsMerge [packed])

-- | Compare concrete query coordinates at their original positions.
axesMatch :: [ElementKey] -> [ElementKey] -> Bool
axesMatch query entry = and (zipWith matches query (map Just entry ++ repeat Nothing))
  where
    matches key@(I.ElementKey axis) stored = haveWildcard axis || Just key == stored

-- | Drop a base when the requested sides contain no postings.
sidePair :: Hat -> I.Pair v -> Maybe (I.Pair v)
sidePair side (I.Pair hs ns)
    | S.null hats && S.null nots = Nothing
    | otherwise = Just (I.Pair hats nots)
  where
    hats = if side == Not then S.empty else hs
    nots = if side == Hat then S.empty else ns

-- | Keep the first nonempty sequence on each side of an overlapping selection.
unionSides :: I.Pair v -> I.Pair v -> I.Pair v
unionSides (I.Pair hs ns) (I.Pair ks ms) = I.Pair (first hs ks) (first ns ms)
  where
    first xs ys = if S.null xs then ys else xs

-- | Replay complete sides in their stored order. unionsMerge on singleton
-- postings inserts keys in encounter order. No query is made on its index.
rebuild :: (HatVal v, HatBaseClass b) => H.HashMap (BasePart b) (I.Pair v) -> Alg v b
rebuild entries = case H.toList entries of
    [] -> Zero
    [(key, I.HatOne v)] -> v .@ merge Hat key
    [(key, I.NotOne v)] -> v .@ merge Not key
    blocks -> unionsMerge (concatMap postings blocks)
  where
    postings (key, I.Pair hs ns) =
        [v .@ merge Hat key | v <- F.toList hs] ++ [v .@ merge Not key | v <- F.toList ns]

-- | Take one absolute value per complete base and round after the sum/difference.
net :: (HatBaseClass b, HatVal v, Real v) => Alg v b -> Rational
net = sum . map abs . H.elems . foldEntries add H.empty
  where
    add out v b = H.insertWith (+) (base b)
        (if isHat b then negate (toRational v) else toRational v) out

-- | Compare numeric observations, treating two NaNs as the same outcome.
sameValue :: (Eq v, Show v) => v -> v -> Property
sameValue actual expected = counterexample (show (actual, expected)) $
    actual == expected || (actual /= actual && expected /= expected)

-- | Observe the shape, ordered terms, rendered keys, and wire representation.
sameAlg :: (HatVal v, Binary v, BaseClass k, HasElementKeys k, Binary k)
        => Alg v (HatBase k) -> Alg v (HatBase k) -> Property
sameAlg actual expected = conjoin
    [ actual === expected
    , observe (foldEntries (\xs v b -> (v,b):xs) [])
    , observe toList
    , observe toASCList
    , observe vals
    , observe bases
    , observe show
    , observe encode
    ]
  where
    observe f = f actual === f expected

-- | A coordinate with an explicit wildcard and arbitrarily many concrete values.
type Axis = Wild Int

-- | A nested pair and an independent coordinate exercise both depths of matching.
type Coordinates = ((Axis, Axis), Axis)

-- | A query can also select the Hat side, the Not side, or both.
type Basis = HatBase Coordinates

-- | A basis shared by both sides of the fixture.
anchor :: Coordinates
anchor = ((Exactly 1, Exactly 2), Exactly 3)

-- | A disjoint basis whose coordinates may be masked independently.
other :: Coordinates
other = ((Exactly 4, Exactly 5), Exactly 6)

-- | Replace the selected leaves of a base with wildcards.
mask :: (Bool, Bool, Bool) -> Coordinates -> Coordinates
mask (x,y,z) ((a,b),c) = ((pick x a, pick y b), pick z c)
  where
    pick wild value = if wild then Wild else value

-- | Record which leaves of the query actually contain a wildcard.
positions :: Coordinates -> (Bool, Bool, Bool)
positions ((a,b),c) = (isWildcard a, isWildcard b, isWildcard c)

-- | Enumerate all subsets of the three query leaves.
masks :: [(Bool, Bool, Bool)]
masks = [(x,y,z) | x <- flags, y <- flags, z <- flags]
  where flags = [False, True]

-- | The input shape distinguishes a singleton from a one-term map.
data Shape = Empty | One | OneInMap | Several deriving (Eq, Show)

-- | Positive amounts in quarter units, followed by the two arguments to balanceBy.
data Sample = Sample Shape [(Int,Basis)] [Basis] [Basis] deriving Show

-- | Draw overlapping patterns and repeated postings with observable sequence order.
genSample :: Gen Sample
genSample = do
    shape <- frequency [(1,pure Empty),(2,pure One),(2,pure OneInMap),(9,pure Several)]
    side <- elements [Not, Hat, HatNot]
    side0 <- elements [Hat, Not]
    v <- chooseInt (1,40)
    stored <- elements (map (\m -> mask m other) masks)
    extra <- shuffle [(v, Not :< anchor), (2*v, Not :< anchor), (3, Hat :< anchor),
                      (7, Hat :< anchor), (1, Hat :< stored), (4, Not :< other)]
    let rows = case shape of
            Empty -> []
            Several -> extra
            _ -> [(v, side0 :< anchor)]
        exact = side :< anchor
        allBases = side :< wildcard
    patternMask <- elements masks
    qs <- frequency
        [(6, pure [side :< mask patternMask anchor])
        ,(1, elements [[], [side :< ((Exactly 99,Wild),Wild)]])
        ,(3, elements [[exact,allBases],[allBases,exact],[exact,exact],[exact,side :< other]])
        ,(1, shuffle [Hat :< anchor,Not :< anchor])]
    minus <- elements [[],[Not :< wildcard],[Hat :< other],[HatNot :< anchor]]
    pure (Sample shape rows qs minus)

-- | Construct a one-term map by reducing two postings on the same side.
ledger :: (Fractional v, HatVal v) => Sample -> Alg v Basis
ledger (Sample OneInMap [(v,b)] _ _) = bar (amount .@ b .+ amount .@ b)
  where amount = fromIntegral v / 4
ledger (Sample _ rows _ _) = fromList [(fromIntegral v / 4) .@ b | (v,b) <- rows]

-- | Compare the projection and its consumers against the same selected postings.
queryResults :: (HatVal v, Real v, Fractional v, Binary v)
             => [Basis] -> [Basis] -> Alg v Basis -> Property
queryResults qs minus input = conjoin
    [ counterexample "proj" $ sameAlg (proj qs input) selected
    , counterexample "projNetNorm" $ sameValue (projNetNorm qs input) (fromRational (net selected))
    , counterexample "balanceBy" $ sameValue (balanceBy qs minus input)
        (fromRational (net selected - net (scan minus input)))
    , counterexample "balanceMapBy . proj" $
        balanceMapBy (Just . snd) (proj qs input) === balanceMapBy (Just . snd) selected
    , counterexample "collapseEntries" $ sameAlg (T.collapseEntries qs relabel input)
        ((.^) selected .+ replaced)
    , counterexample "collapseNetEntries" $ sameAlg (T.collapseNetEntries qs relabel input)
        ((.^) selected .+ bar replaced)
    ]
  where
    selected = scan qs input
    relabel (ab,_) = (ab, Wild)
    replaced = mapBasePart relabel selected

-- | Measure the generated input and output shapes while checking both value types.
smallProperty :: Property
smallProperty = checkCoverage $ forAll genSample $ \s@(Sample _ _ qs minus) ->
    forAll arbitrary $ \useDecimal ->
    let input = ledger s :: Alg Double Basis
        projected = scan qs input
        rows = bases input
        keys = L.nub (map base rows)
        sides k = [hat b | b <- rows, base b == k]
        maskList = map (positions . base) qs
        singleResult = case projected of { _ :@ _ -> True; _ -> False }
        single = case input of { _ :@ _ -> True; _ -> False }
        oneMap = case input of { I.Liner {} -> length rows == 1; _ -> False }
        missedSide = or [ignoreWildcard k (base q) == k && hat q /= HatNot
                          && notElem (hat q) (sides k) | q <- qs, k <- keys]
        paired = case qs of
            [p,q] -> [(base p,base q)]
            _ -> []
        contains p q = not (haveWildcard p) && haveWildcard q && ignoreWildcard p q == p
        disjoint (p,q) = not (haveWildcard p || haveWildcard q) && p /= q
        checks =
            [(25,useDecimal,"MoneyDecimal"), (25,not useDecimal,"Double")
            ,(2,isZero input,"Zero"), (5,single,"Single"), (5,oneMap,"one-term Liner")
            ,(8,any (\k -> length (L.nub (sides k)) == 1) keys,"one side")
            ,(8,any (\k -> all (\h -> length (filter (==h) (sides k)) >= 2) [Hat,Not]) keys,
                "both sides repeated")
            ,(1,null qs,"no queries"), (2,missedSide,"selected side absent")
            ,(1,any ((== ((Exactly 99,Wild),Wild)) . base) qs,"absent coordinate")
            ,(1,length qs > length (L.nub qs),"duplicate")
            ,(1,any (uncurry contains) paired,"exact then wildcard")
            ,(1,any (uncurry (flip contains)) paired,"wildcard then exact")
            ,(1,any disjoint paired,"disjoint patterns")
            ,(2,all (\h -> elem (h :< anchor) qs && elem h (sides anchor)) [Hat,Not],
                "overlap with complementary sides")
            ,(3,isZero projected,"empty result"), (3,singleResult,"single result")
            ,(5,length (bases projected) > 1,"multiple result")
            ,(30,not (isZero projected),"nonempty result")]
            ++ [(1,elem m maskList,"query # " ++ show m) | m <- masks]
            ++ [(8,elem h (map hat qs),show h) | h <- [Not,Hat,HatNot]]
            ++ [(4,any (get . positions) keys,label) | (get,label) <-
                [(\(a,_,_) -> a,"stored # first"),(\(_,b,_) -> b,"stored # second"),
                 (\(_,_,c) -> c,"stored # third")]]
    in covers checks $ if useDecimal
        then queryResults qs minus (ledger s :: Alg MoneyDecimal Basis)
        else queryResults qs minus input

-- | Apply every lower bound to the same population of successful tests.
covers :: [(Double,Bool,String)] -> Property -> Property
covers checks prop = foldr (\(limit,yes,name) -> cover limit yes name) prop checks

-- | Each of the three axes has exactly n hits for 0. No row has 0 on
-- two axes. The skew variant has a constant first and two unique axes.
largeProperty :: Property
largeProperty = checkCoverage $ forAll (elements sizes) $ \n ->
    forAll (frequency [(4,pure False),(1,pure True)]) $ \skew ->
    forAll (elements [HatNot,Not]) $ \side ->
    let rows
            | skew = [(0,i,i) | i <- [2..n+1]]
            | otherwise = concat [[(0,1,i),(i,0,1),(1,i,0)] | i <- [2..n+1]]
        concrete (a,b,c) = (Exactly a,Exactly b,Exactly c)
        input = unionsMerge [fromIntegral i .@ Not :< concrete row
                             | (i,row) <- zip [1::Int ..] rows]
                :: Alg Double (HatBase (Axis,Axis,Axis))
        zero = Exactly 0
        qs = map (side :<) [(zero,zero,Wild),(Wild,zero,zero),(zero,Wild,zero),
                             (zero,Wild,Wild),(Wild,zero,Wild),(Wild,Wild,zero)]
        coords = map base (bases input)
        columns = [[a | (a,_,_) <- coords],[b | (_,b,_) <- coords],[c | (_,_,c) <- coords]]
        counts = map (length . filter (==zero)) columns
        selected = scan qs input
        emptyIntersection = not (any (\(a,b,_) -> a == zero && b == zero) coords)
        checks = [(1,count == k,"axis " ++ show axis ++ " count " ++ show k)
                  | (axis,count) <- zip [1::Int ..] counts, k <- sizes]
            ++ [(2,length coords >= 200,"200+ bases")
               ,(3,all (>=31) counts && emptyIntersection,"large sets with empty intersection")
               ,(3,case map (Set.size . Set.fromList) columns of
                     [1,b,c] -> b > 1 && b == length coords && c == b
                     _ -> False,"constant and unique axes")]
    in covers checks $ conjoin
        [sameAlg (proj qs input) selected
        ,sameAlg (proj (take 3 qs) input) (scan (take 3 qs) input)
        ,sameValue (projNetNorm qs input) (fromRational (net selected))
        ,sameValue (balanceBy qs (take 1 qs) input)
             (fromRational (net selected - net (scan (take 1 qs) input)))]
  where
    sizes = [0,1,31,32,33,63,64,65,70]

-- | Change a ledger before querying the resulting map.
data Operation = ReverseSides | Scale | Reduce | Compress | AddNew | AddExisting
    deriving (Bounded, Enum, Eq, Show)

-- | Force a wildcard query on the original ledger only in the warm cases.
afterProperty :: Property
afterProperty = checkCoverage $ forAll arbitrary $ \warm ->
    forAll (elements [minBound..maxBound]) $ \op ->
    forAll (chooseInt (2,50)) $ \v ->
    let input = fromIntegral v .@ Not :< anchor
             .+ 1              .@ Hat :< anchor
             .+ 4              .@ Hat :< other :: Alg Double Basis
        query = [HatNot :< mask (True,False,False) anchor]
        new = ((Exactly 8,Exactly 2),Exactly 3)
        changed = case op of
            ReverseSides -> (.^) input
            Scale        -> 2 .* input
            Reduce       -> (.-) input
            Compress     -> compress input
            AddNew       -> input .+ 3 .@ Not :< new
            AddExisting  -> input .+ 5 .@ Not :< anchor
        previous = if warm then norm (proj query input) else 0
    in covers [(2,warm == w && op == o,show o ++ if w then " warm" else " cold")
              | w <- [False,True], o <- [minBound..maxBound]] $
        previous `seq` queryResults query [Hat :< wildcard] changed

-- | Net by base within each selected note and round the sum across notes.
journalProperty :: Property
journalProperty = forAll genSample $ \s@(Sample _ _ qs _) ->
    forAll (elements [[],[1],[2],[3],[1,1,2],[-1],[2,-1]]) $ \ns ->
    let input = ledger s :: Alg Double Basis
        notes = H.fromList [(1::Int,input),(2,(.^) input)]
        journal = J.fromMap notes
        allSelected = H.map (scan qs) notes
        chosen = H.filterWithKey (\k _ -> null ns || elem J.plank ns || elem k ns) allSelected
        journalAgrees op actual expected =
            let ref = J.fromMap expected
            in counterexample op $ conjoin
                [ J.toMap actual === J.toMap ref
                , show actual === show ref
                , encode actual === encode ref
                ]
        magnitude = fromRational . sum . map net . H.elems
    in conjoin
        [journalAgrees "projWithBase" (J.projWithBase qs journal) allSelected
        ,journalAgrees "projWithNoteBase" (J.projWithNoteBase ns qs journal) chosen
        ,sameValue (J.projWithBaseNetNorm qs journal) (magnitude allSelected)
        ,sameValue (J.projWithNoteBaseNetNorm ns qs journal) (magnitude chosen)]

-- | Compute the signed source amount using separate scans for the two sides.
sourceProperty :: Property
sourceProperty = forAll (elements [Cash,Sales,AccountTitle]) $ \account ->
    forAll (resize 12 (listOf row)) $ \rows ->
    let input = fromList [fromIntegral v .@ h :< k | (v,h,k) <- rows]
        amount = norm (scan [Not :< account] input) - norm (scan [Hat :< account] input)
        expected
            | account == AccountTitle || amount <= 0 = Left (A.NoSourceAmount account)
            | otherwise = Right amount
    in A.sourceAmount (A.AmountIn account input) === expected
  where
    row = (,,) <$> chooseInt (1,25) <*> elements [Not,Hat] <*> elements [Cash,Sales,AccountTitle]

-- | Equality ignores the diagnostic label. The optional third axis can be
-- absent, have the query's type, or have a different runtime type.
data Extra = Number Axis | Omitted | Flag (Wild Bool) deriving (Eq, Show, Generic)

-- | The firm and item determine equality. The label is observable in rendered keys and bytes.
data Key = Key Axis Axis Extra deriving (Show, Generic)

instance Binary Extra

instance Binary Key

-- | Only these coordinates determine equality and ordering of fixture keys.
identity :: Key -> (Axis,Axis)
identity (Key firm item _) = (firm,item)

instance Eq Key where
    a == b = identity a == identity b

instance Ord Key where
    compare a b = compare (identity a) (identity b)

instance Hashable Key where
    hashWithSalt salt _ = salt

instance Element Key where
    wildcard = Key Wild Wild (Number Wild)
    haveWildcard (Key a b extra) = haveWildcard (a,b) || case extra of
        Number c -> isWildcard c
        Flag c   -> isWildcard c
        Omitted  -> False
    equal a b = identity a .== identity b
    ignoreWildcard (Key a b _) (Key c d extra) =
        Key (ignoreWildcard a c) (ignoreWildcard b d) extra

instance BaseClass Key

instance HasElementKeys Key where
    toElementKeys (Key a b extra) = [I.ElementKey a,I.ElementKey b] ++ case extra of
        Number c -> [I.ElementKey c]
        Omitted  -> []
        Flag c   -> [I.ElementKey c]

-- | Expose the part of a returned key that ordinary equality cannot distinguish.
tag :: Key -> Extra
tag (Key _ _ extra) = extra

-- | All group labels compare equal so M.insertWith exposes which key survived.
newtype Group = Group Extra deriving Show

instance Eq Group where
    _ == _ = True

instance Ord Group where
    compare _ _ = EQ

-- | Fix key representatives and the treatment of ragged and heterogeneous coordinates.
keyCases :: IO ()
keyCases = do
    let n = Exactly
        key a b c = Key (n a) (n b) (Number (n c))
        k = key 1 1 7
        mkInput a = 1 .@ Not :< a .+ 2 .@ Not :< key 2 2 9 .+ 3 .@ Not :< key 3 3 9
                    :: Alg Double (HatBase Key)
        wildcardKey = Key (n 1) Wild (Number Wild)
        query = [Not :< Key (n 1) Wild (Number (n 9))]
        tags qs = map (tag . base) . bases . proj qs
        expect title = assertEqual ("query oracle: " ++ title)
        exact = Not :< key 1 1 9
        wild = Not :< wildcardKey
    -- A sole candidate can come from a larger algebra. Preserve the
    -- original singleton/indexed distinction independently per note.
    let single = 1 .@ Not :< k :: Alg Double (HatBase Key)
        inputs = [single, proj [wild] (mkInput k), bar (single .+ single),
                  mkInput k, mkInput (Key (n 1) (n 1) Omitted),
                  mkInput (Key (n 1) (n 1) (Flag (n True)))]
        book = J.fromList (zipWith (J..|) inputs [0 :: Int ..])
    forM_ [query, [exact], [wild], [wild,exact], [exact,wild]] $ \qs -> do
        forM_ inputs $ \a -> do
            let selected = AStream.sigma [a] id (AStream.proj qs)
                ordinary = proj qs (sigma [a] id)
            expect "stream index amounts" (vals ordinary) (vals selected)
            expect "stream index labels" (map (tag . base) (bases ordinary))
                (map (tag . base) (bases selected))
        let splitRows = [single, 1 .@ Not :< key 2 2 9]
            byNote = [x J..| (0::Int) | x <- splitRows]
        expect "stream index across rows" (proj qs (sigma splitRows id))
            (AStream.sigma splitRows id (AStream.proj qs))
        expect "stream index across journal rows"
            (J.toMap (J.projWithBase qs (J.sigma byNote id)))
            (J.toMap (JStream.sigma byNote id (JStream.projWithBase qs)))
        let indexed = bar (single .+ single)
            zero = 0 .@ Not :< k
        forM_ [[single,indexed], [indexed,single], [zero,single], [zero,indexed]] $ \parts -> do
            let same = [x J..| (0::Int) | x <- parts]
                ref = J.sigma same id
                (onlyBase, both) = JStream.sigma same id $
                    (,) <$> JStream.projWithBase qs <*> JStream.projWithNoteBase [0] qs
            expect "mixed representations on one note"
                (J.toMap (J.projWithBase qs ref)) (J.toMap onlyBase)
            expect "mixed representations with note restriction"
                (J.toMap (J.projWithNoteBase [0] qs ref)) (J.toMap both)
        let projected = JStream.sigma [book] id (JStream.projWithBase qs)
        expect "stream index per note" (J.toMap (J.projWithBase qs (J.sigma [book] id))) (J.toMap projected)
    expect "whole equality and conflicting coordinate" [] (tags query (mkInput k))
    expect "single uses whole equality" [Number (n 7)]
        (tags query (1 .@ Not :< k :: Alg Double (HatBase Key)))
    expect "missing third coordinate" [] (tags query (mkInput (Key (n 1) (n 1) Omitted)))
    expect "third coordinate of different type" []
        (tags query (mkInput (Key (n 1) (n 1) (Flag (n True)))))
    expect "exact key label" [Number (n 9)] (tags [exact] (mkInput k))
    expect "wildcard key label" [Number (n 7)] (tags [wild] (mkInput k))
    expect "exact then wildcard key label" [Number (n 9)] (tags [exact,wild] (mkInput k))
    expect "wildcard then exact key label" [Number (n 7)] (tags [wild,exact] (mkInput k))
    let twoSides = 2 .@ Hat :< k .+ 1 .@ Not :< k :: Alg Double (HatBase Key)
    expect "HatNot selects both sides" [2,1] (vals (proj [HatNot :< wildcard] twoSides))
    -- A concrete label on a wildcard query selects the representative path.
    -- The amounts tell each side from the other and from the balance of both.
    let labelled = key 1 1 9
        bothSides = 4 .@ Hat :< labelled .+ 1 .@ Not :< labelled :: Alg Double (HatBase Key)
        patternKey = Key (n 1) Wild (Number (n 9))
    expect "representative selects Not" 1 (projNetNorm [Not :< patternKey] bothSides)
    expect "representative selects Hat" 4 (projNetNorm [Hat :< patternKey] bothSides)
    let colliding = 1 .@ Not :< k .+ 2 .@ Not :< key 2 2 9 :: Alg Double (HatBase Key)
        groups = balanceMapBy (Just . Group . tag) (proj [HatNot :< wildcard] colliding)
    expect "collision group representative" [(Number (n 7),3)]
        [(v,total) | (Group v,total) <- M.toList groups]

-- | Vary insertion order and compare labels even when projected algebras compare equal.
collisionProperty :: Property
collisionProperty = checkCoverage $ forAll (shuffle [1..4::Int]) $ \order ->
    forAll (elements [1..4]) $ \count ->
    let key i = Key (Exactly i) (Exactly 1) (Number (Exactly i))
        input = fromList [fromIntegral i .@ Not :< key i | i <- take count order]
                :: Alg Double (HatBase Key)
        keys = L.nub (map base (bases input))
        qs = [HatNot :< wildcard]
        exact = Not :< Key (Exactly 1) (Exactly 1) (Number (Exactly 99))
        different = Not :< Key (Exactly 1) Wild (Number (Exactly 3))
        cases = [qs, exact:qs, qs ++ [exact], [different]]
        labels x = [(v,total) | (Group v,total) <- M.toList (balanceMapBy (Just . Group . tag) x)]
    in cover 40 (length (L.nub (map hash keys)) < length keys) "colliding bases" $
        conjoin [conjoin [sameAlg actual expected, labels actual === labels expected]
                | patterns <- cases, let actual = proj patterns input
                                     , let expected = scan patterns input]

-- | Check directional matching, the binary64 rounding boundary, and note-local netting.
fixedCases :: IO ()
fixedCases = do
    let expect title = assertEqual ("query oracle: " ++ title)
        noAxis = 5 .@ Not :< ((Wild,Exactly 2),Exactly 3) :: Alg Double Basis
        allBases = [HatNot :< wildcard]
        exact = [Not :< anchor]
        x = 9007199254740992 .@ Not :< anchor
         .+                1 .@ Not :< anchor
         .+                1 .@ Not :< other :: Alg Double Basis
        journal = J.fromList
            [(8 .@ Not :< anchor .+ 3 .@ Hat :< anchor) J..| (1::Int),
              5 .@ Hat :< anchor J..| 2] :: J.Journal Int Double Basis
    expect "concrete misses stored wildcard" [] (vals (proj exact noAxis))
    expect "wildcard includes stored wildcard" [5] (vals (proj allBases noAxis))
    let nested = [HatNot :< ((Exactly 1,Wild),Wild)]
    expect "partial nested coordinate alone" [9007199254740992,1] (vals (proj nested x))
    expect "round after summing residuals" 9007199254740994 (projNetNorm allBases x)
    expect "overlap selects each posting once" 9007199254740994 (projNetNorm (allBases ++ exact) x)
    expect "round after subtracting residuals" 9007199254740992
        (balanceBy exact [Not :< other] x)
    expect "balance before rounding either side" 2
        (balanceBy allBases [Not :< anchor] (x .+ 1 .@ Not :< other))
    let split = J.fromList
            [(9007199254740992 .@ Not :< anchor .+ 1 .@ Not :< anchor) J..| (1::Int),
             1 .@ Not :< anchor J..| 2] :: J.Journal Int Double Basis
    expect "round after adding note residuals" 9007199254740994
        (J.projWithBaseNetNorm allBases split)
    expect "cancel within notes" 10 (J.projWithBaseNetNorm allBases journal)
    expect "missing note" 0 (J.projWithNoteBaseNetNorm [3] allBases journal)
    expect "empty note list selects all notes" 10 (J.projWithNoteBaseNetNorm [] allBases journal)
    expect "missing note projection" True
        (H.null (J.toMap (J.projWithNoteBase [3] allBases journal)))
    expect "empty note list projection" (J.toMap journal)
        (J.toMap (J.projWithNoteBase [] allBases journal))

-- | Run fixed examples before the differential properties and print their coverage.
runTests :: IO ()
runTests = do
    keyCases
    fixedCases
    mapM_ run
        [("query outputs and masks",smallProperty),("candidate counts",largeProperty)
        ,("queries after algebra operations",afterProperty),("colliding keys",collisionProperty)
        ,("journal queries",journalProperty),("adjustment source",sourceProperty)]
  where
    run (name,p) = do
        result <- quickCheckWithResult stdArgs {chatty=False} p
        putStr (output result)
        unless (isSuccess result) (fail ("query oracle: " ++ name))
        putStrLn ("[PASS] query oracle: " ++ name)
