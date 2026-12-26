{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | The simulation ledger shares immutable columns between rebuilds.
-- Start with t'Ledger' and its recent chunks. 'append' records terms,
-- 'settledLedger' merges the chunks, and 'carry' replaces expired notes.
-- Both pending reads and rebuilds use the same ordered increments.
module ExchangeAlgebra.Simulation.Ledger.Columns
  ( Ledger(Ledger)
  , Columns(names, books, notes, nets, nots, hats, flows, missingSides, missingGroups,
            netMaps, sideMaps)
  , Recent(recentRows, recentCleared, recentBases, recentChanges)
  , Changes(changedParts, changedGroups, changedFlows)
  , PartChanges(touched, netView, sideView)
  , Flow(..)
  , Sparse(Sparse, sparseIds)
  , Book
  , Totals(Totals)
  , emptyColumns
  , withMaps
  , bookOf
  , viewIn
  , changes
  , knownBases
  , idOf
  , netOf
  , present
  , unmarked
  , totalsIn
  , flowsIn
  , flowOf
  , membersIn
  , netFlow
  , journalOf
  , encode
  , append
  , appendChunk
  , appendTree
  , forgetFlows
  , settledLedger
  , tidied
  , carry
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Control.Monad (foldM, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Lazy as LazyMap
import qualified Data.HashMap.Strict as HashMap
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import Data.Int (Int32)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy(..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)

import ExchangeAlgebra.Algebra (Alg)
import ExchangeAlgebra.Algebra.Base (HatBaseClass(..))
import ExchangeAlgebra.Algebra.Value (HatVal(..))
import ExchangeAlgebra.Journal (Journal, Note)
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Ledger.Dictionary
import ExchangeAlgebra.Simulation.Ledger.Entries hiding (grouped)
import qualified ExchangeAlgebra.Simulation.Ledger.Entries as Entries

-- * Ledger

-- | The latest balance and side totals for one number.
data Totals = Totals !Double !Double !Double

-- | Positive amounts of some bases, by id in the order of the dictionary.
-- Invariant: the two vectors have equal lengths. Ids follow dictionary order.
data Sparse = Sparse
    { sparseIds     :: {-# UNPACK #-} !(U.Vector Int32)
    , sparseAmounts :: {-# UNPACK #-} !(U.Vector Double) }

-- | Flows of one note on each side.
data Flow = Flow
    { flowNot :: {-# UNPACK #-} !Sparse
    , flowHat :: {-# UNPACK #-} !Sparse }

-- | Select the column indicated by the side bit.
flowSide :: Bool -> Flow -> Sparse
flowSide isHat' = if isHat' then flowHat else flowNot

-- | Entries of one note, newest chunk first, and their algebra, built on first use.
data Book b = Book { bookRows :: ![Rows], bookAlgebra :: Alg Double b }

-- | What a rebuild replaces as a whole. Later versions of a ledger share it until the next rebuild.
-- Invariant: nets, nots and hats share one slot per dictionary number.
-- Exclusion sets contain only components missing from a decoded index.
data Columns n b = Columns
    { names    :: !(Dict b)
    , books    :: !(HashMap n (Book b))
    , notes    :: !Int                     -- number of books
    , nets     :: !(U.Vector Double)       -- negative zero: absent from the net index
    , nots     :: !(U.Vector Double)
    , hats     :: !(U.Vector Double)
    , flows    :: !(HashMap n Flow)
    , missingSides  :: !(Set (PartKey b))
    , missingGroups :: !(Set (PartKey b))
    , netMaps  :: V.Vector (HashMap (BasePart b) Double)
    , sideMaps :: V.Vector (HashMap (BasePart b) (Double, Double))
    , settledAlgebras :: HashMap n (Alg Double b)   -- of the books
    , settledJournal  :: Journal n Double b }       -- of these algebras

-- | Entries appended since the columns were rebuilt.
-- Invariant: the two lists partition the pending chunks at the last flow reset.
-- Their terms count towards the next rebuild, including terms already summed.
-- The set holds the notes of recentRows with settled flows, and recentFlows counts those flows.
data Recent n b = Recent
    { recentCount   :: !Int                                        -- entries
    , recentNew     :: !Int                                        -- bases the dictionary lacks
    , recentNotes   :: !(HashSet n)
    , recentFlows   :: !Int
    , recentCleared :: ![(n, Chunk)]  -- Before the last flow reset, newest first.
    , recentRows    :: ![(n, Chunk)]                                -- since then, newest first
    , recentIds     :: !(HashMap (BasePart b) Int)                 -- bases the dictionary lacks
    , recentBases   :: !(IntMap (BasePart b))
    , recentChanges :: Changes n b }                               -- built when a balance is read

-- | Current values of what the recent entries changed.
-- Invariant: each value includes the settled amount and all later increments
-- in posting order. Flow values omit increments before the last reset.
data Changes n b = Changes
    { changedTotals :: !(IntMap Totals)
    , changedFlows  :: !(HashMap n (IntMap Double))  -- Keyed by flowCode.
    , changedParts  :: !(HashMap (PartKey b) (PartChanges b))
    , changedGroups :: !(HashMap (Group b) (Set (PartKey b))) }

-- | A component with recent entries. The views share the unchanged part of the earlier map.
-- Invariant: touched lists every base with a pending entry in this component.
data PartChanges b = PartChanges
    { touched  :: !(Map (BasePart b) Int)               -- every base with a recent entry
    , netView  :: HashMap (BasePart b) Double
    , sideView :: HashMap (BasePart b) (Double, Double) }

-- | The immutable columns and the subsequent postings of one version.
data Ledger n b = Ledger { columns :: !(Columns n b), recent :: !(Recent n b) }

tidyRatio :: Int
tidyRatio = 8

-- | The size of what a rebuild copies, given the number of new bases in the next entries. The
-- components outlive their bases, so they can outnumber them. So can the flows of the notes with
-- recent entries, which a rebuild writes anew. New bases renew the unread algebra of every note.
rebuildCost :: Ledger n b -> Int -> Int
rebuildCost (Ledger cols before) added = 256 + copied + renewed
  where
    dict   = names cols
    copied = dictSize dict `max` V.length (dictParts dict) `max` recentFlows before
    renewed
        | recentNew before + added == 0 = 0
        | otherwise                     = notes cols

-- | The initial state of the incremental indexes.
noChanges :: Changes n b
noChanges = Changes IntMap.empty HashMap.empty HashMap.empty HashMap.empty

-- | Start a fresh buffer after each rebuild.
noRecent :: Recent n b
noRecent = Recent 0 0 HashSet.empty 0 [] [] HashMap.empty IntMap.empty noChanges

-- | An empty dictionary, journal and indexes.
emptyColumns :: (Note n, Partition b) => Ledger n b
emptyColumns = Ledger initial noRecent
  where
    initial = Columns emptyDict HashMap.empty 0 U.empty U.empty U.empty HashMap.empty
                      Set.empty Set.empty V.empty V.empty HashMap.empty mempty

-- | Include newly numbered bases when assigning the next number.
knownBases :: Ledger n b -> Int
knownBases (Ledger cols new) = dictSize (names cols) + recentNew new

-- | Negative zero alone denotes an absent balance.
present :: Double -> Bool
present net = not (isNegativeZero net)

-- | Remove the absence marker explicitly. GHC can simplify addition of zero away.
unmarked :: Double -> Double
unmarked value
    | value == 0 = 0
    | otherwise  = value

-- | Find a cached view by its component key.
viewAt :: Partition b
       => Dict b
       -> V.Vector (HashMap (BasePart b) v)
       -> PartKey b
       -> HashMap (BasePart b) v
viewAt dict maps part = case partOf dict part of
    -1 -> HashMap.empty
    at -> maps V.! at

-- | Delay each component map until its first lookup.
viewsOf :: Partition b => Dict b -> (Int -> Maybe v) -> V.Vector (HashMap (BasePart b) v)
viewsOf dict pick = V.generate (V.length (dictParts dict)) $ \at -> HashMap.fromList
    [(key, value) | (key, i) <- basesIn dict (rangeAt dict at), Just value <- [pick i]]

-- | Cache each component and the journal on first use. None of them captures the whole ledger.
withMaps :: (Note n, Partition b) => Columns n b -> Columns n b
withMaps cols = cols
    { netMaps  = viewsOf dict balance
    , sideMaps = viewsOf dict sides
    , settledAlgebras = algebras
    , settledJournal  = Journal.fromMap algebras }
  where
    algebras = LazyMap.map bookAlgebra shelf
    !dict   = names cols
    !shelf  = books cols
    !column = nets cols
    !lefts  = nots cols
    !rights = hats cols
    balance :: Int -> Maybe Double
    balance i
        | present net = Just net
        | otherwise   = Nothing
      where
        !net = column U.! i
    sides :: Int -> Maybe (Double, Double)
    sides i
        | left > 0 || right > 0 = Just (left, right)
        | otherwise             = Nothing
      where
        !left  = lefts U.! i
        !right = rights U.! i

-- | Recent numbers start just beyond the settled dictionary.
nameIn :: Dict b -> IntMap (BasePart b) -> Int -> BasePart b
nameIn dict new i | i < dictSize dict = dictBases dict V.! i
                  | otherwise = new IntMap.! i

-- | What the recent entries changed, or nothing without forcing it when there are none.
changes :: Ledger n b -> Maybe (Changes n b)
changes ledger | recentCount (recent ledger) == 0 = Nothing
               | otherwise = Just
                           $ recentChanges
                           $ recent ledger

-- | One view of a component: the incremental one when this component has changed.
viewIn :: Partition b
       => (PartChanges b -> HashMap (BasePart b) v)
       -> (Columns n b -> V.Vector (HashMap (BasePart b) v))
       -> Ledger n b
       -> PartKey b
       -> HashMap (BasePart b) v
viewIn updated settled ledger part = maybe unchanged updated changed
  where
    cols      = columns ledger
    changed   = changes ledger >>= HashMap.lookup part . changedParts
    unchanged = viewAt (names cols) (settled cols) part

-- | Search settled numbers first. A miss in both tables returns -1.
idOf :: Partition b => Ledger n b -> BasePart b -> Int
idOf ledger key = case seek (dictBases dict) (dictSlots dict) key of
    -1 | HashMap.null ids -> -1
       | otherwise -> HashMap.lookupDefault (-1) key ids
    known -> known
  where
    dict = names (columns ledger)
    ids  = recentIds (recent ledger)

-- | Unseen numbers start with no balance and zero totals.
settledTotals :: Columns n b -> Int -> Totals
settledTotals cols i
    | i >= 0 && i < U.length (nets cols) =
        Totals (nets cols U.! i) (nots cols U.! i) (hats cols U.! i)
    | otherwise = Totals (-0.0) 0 0

-- | The net of an id, marked by negative zero when absent.
netOf :: Ledger n b -> Int -> Double
netOf ledger i = case changes ledger >>= IntMap.lookup i . changedTotals of
    Just (Totals net _ _) -> net
    Nothing | i >= 0 && i < U.length settled -> settled U.! i
            | otherwise                      -> -0.0
  where
    settled = nets (columns ledger)

-- | Join two ascending lists, keeping the second on equal keys.
overlay :: Ord k => [(k, v)] -> [(k, v)] -> [(k, v)]
overlay [] ys = ys
overlay xs [] = xs
overlay (x : xs) (y : ys) = case compare (fst x) (fst y) of
    LT -> x : overlay xs (y : ys)
    EQ -> y : overlay xs ys
    GT -> y : overlay (x : xs) ys

-- | The settled flow of a base on one side, zero when absent.
settledFlow :: Dict b
            -> Flow
            -> Bool
            -> Int
            -> Double
settledFlow dict flow isHat' i
    | i < 0 || i >= dictSize dict = 0
    | at < U.length ids, fromIntegral (ids U.! at) == i = amounts U.! at
    | otherwise = 0
  where
    sparse  = flowSide isHat' flow
    ids     = sparseIds sparse
    amounts = sparseAmounts sparse
    at      = firstFrom dict ids
            $ fromIntegral
            $ dictPlaces dict U.! i

-- | Where the ids at or after a place of the order start, among ids in that order.
firstFrom :: Dict b -> U.Vector Int32 -> Int -> Int
firstFrom dict ids place = around earlier size guess
  where
    earlier :: Int -> Bool
    earlier k = fromIntegral (places' U.! i) < place
      where i = fromIntegral (ids U.! k)
    !places' = dictPlaces dict
    !size    = U.length ids
    -- Ids spread evenly over the order are found at once. The product can overflow a 32-bit
    -- 'Int', which makes the guess worse but not the result.
    !guess
        | size == dictSize dict = place
        | otherwise             = max 0 (place * size `div` max 1 (dictSize dict))

-- | The bases of a component that satisfy a test, ascending, with their totals.
totalsIn :: Partition b => (BasePart b -> Bool) -> Ledger n b -> PartKey b -> [(BasePart b, Totals)]
totalsIn wanted ledger part = case changes ledger of
    Nothing -> settled
    Just Changes { changedTotals = totals, changedParts = parts } ->
      case HashMap.lookup part parts of
        Nothing    -> settled
        Just added -> overlay settled
            [(key, totals IntMap.! i) | (key, i) <- Map.toAscList (touched added), wanted key]
  where
    cols    = columns ledger
    dict    = names cols
    settled = [ (key, settledTotals cols i)
              | (key, i) <- basesIn dict (rangeOf dict part), wanted key ]

-- | Interleave Not and Hat in the pending flow index.
flowCode :: Bool -> Int -> Int
flowCode isHat' i = if isHat' then 2 * i + 1 else 2 * i

-- | Initial flows for an unseen note.
noFlow :: Flow
noFlow = Flow noSparse noSparse

-- | A side without entries.
noSparse :: Sparse
noSparse = Sparse U.empty U.empty

-- | Not minus Hat of a base over the selected notes, added in ascending note order.
netFlow :: forall n b. (Note n, Partition b) => (n -> Bool) -> Ledger n b -> BasePart b -> Double
netFlow selected ledger = \key ->
    let !i = idOf ledger key
    in foldl' (\total side -> total + (side False i - side True i)) 0 sides
  where
    cols  = columns ledger
    moved = maybe HashMap.empty changedFlows (changes ledger)
    known = HashMap.map (const ()) (flows cols)
    allNotes = HashMap.keys
             $ HashMap.union known
             $ HashMap.map (const ()) moved
    sides :: [Bool -> Int -> Double]
    sides = map (flowOf ledger) (sort (filter selected allNotes))

-- | The flow of a base in a note on one side, zero when absent. Bases share the lookup of the note.
flowOf :: (Note n, Partition b)
       => Ledger n b
       -> n
       -> Bool
       -> Int
       -> Double
flowOf ledger note = \isHat' i ->
    fromMaybe (settledFlow dict settled isHat' i) (IntMap.lookup (flowCode isHat' i) now)
  where
    dict    = names (columns ledger)
    settled = HashMap.lookupDefault noFlow note (flows (columns ledger))
    now     = maybe IntMap.empty (HashMap.lookupDefault IntMap.empty note . changedFlows)
            $ changes ledger
{-# INLINE flowOf #-}

-- | The bases of a component with a flow in a note on one side that satisfy a test, ascending.
flowsIn :: (Note n, Partition b)
        => (BasePart b -> Bool)
        -> Ledger n b
        -> n
        -> Bool
        -> PartKey b
        -> [(BasePart b, Double)]
flowsIn wanted ledger note isHat' part = maybe settled (overlay settled) $ do
    now     <- changes ledger
    amounts <- HashMap.lookup note (changedFlows now)
    added   <- HashMap.lookup part (changedParts now)
    pure [ (key, amount) | (key, i) <- Map.toAscList (touched added)
                         , Just amount <- [IntMap.lookup (flowCode isHat' i) amounts], wanted key ]
  where
    cols = columns ledger
    dict = names cols
    Sparse ids amounts' = maybe noSparse (flowSide isHat')
                        $ HashMap.lookup note
                        $ flows cols
    Range from to = rangeOf dict part
    settled | from >= to || U.null ids = []
            | otherwise =
                [ (key, amounts' U.! at)
                | at <- [low .. firstFrom dict ids to - 1]
                , let key = dictBases dict V.! fromIntegral (ids U.! at), wanted key ]
      where low = firstFrom dict ids from

-- | Members of the group include recently introduced components. A decoded ledger
-- can have components that never occurred in its stored group index.
membersIn :: forall n b. Partition b => Ledger n b -> Group b -> [PartKey b]
membersIn ledger wanted = case changes ledger >>= HashMap.lookup wanted . changedGroups of
    Nothing    -> settled
    Just added -> Set.toAscList
                $ Set.union added
                $ Set.fromDistinctAscList settled
  where
    cols   = columns ledger
    absent = missingGroups cols
    listed = members (names cols) wanted
    settled | Set.null absent = listed
            | otherwise       = filter (`Set.notMember` absent) listed

-- * Deferred updates

-- | The bases of one component in a chunk, each with its id and its totals after the chunk.
data Touches b = NoTouch | Touch !Int !(BasePart b) !Double !Double !Double !(Touches b)

-- | Fold the completed totals of one run.
foldTouches :: forall acc b. (acc -> Int -> BasePart b -> Double -> Double -> Double -> acc)
            -> acc
            -> Touches b
            -> acc
foldTouches step = go
  where
    go :: acc -> Touches b -> acc
    go !acc NoTouch = acc
    go !acc (Touch i key net left right rest) = go (step acc i key net left right) rest
{-# INLINE foldTouches #-}

-- | Replace the touched bases. The views refer to the earlier views and the touched bases only.
touch :: Partition b => PartChanges b -> Touches b -> PartChanges b
touch (PartChanges bases net side) new = PartChanges
    (foldTouches include bases new)
    (foldTouches (\view _ key value _ _ -> HashMap.insert key value view) net new)
    (foldTouches (\view _ key _ left right -> HashMap.insert key (left, right) view) side new)
  where
    include :: Ord k
            => Map k Int
            -> Int
            -> k
            -> Double
            -> Double
            -> Double
            -> Map k Int
    include found i key _ _ _
        | Map.member key found = found
        | otherwise            = Map.insert key i found

-- | The component views and the groups extended by a chunk.
data Placed b = Placed !(HashMap (PartKey b) (PartChanges b)) !(HashMap (Group b) (Set (PartKey b)))

-- | Finished runs by component, then the component, the last id, and the bases of the current run.
data Run b = Run !(HashMap (PartKey b) (Touches b)) !(Maybe (PartKey b)) !Int !(Touches b)

-- | Add the entries of a chunk to the changes. The result must not refer to the ledger: an unread
-- chain of changes would keep every earlier version.
change :: forall n b. (Note n, Partition b)
       => Columns n b
       -> IntMap (BasePart b)
       -> Changes n b
       -> n
       -> Chunk
       -> Changes n b
change cols@Columns { names = dict, netMaps = netViews, sideMaps = sideViews } basesNow
       (Changes totals moved parts groups) note rows =
    Changes totalsNow (HashMap.insert note sidesNow moved) partsNow groupsNow
  where
    proxy = Proxy :: Proxy b
    totalsNow = pureAdds total totals rows
    total :: IntMap Totals -> Int -> Double -> Double -> Double -> IntMap Totals
    total found i delta notValue hatValue = IntMap.insert i updated found
      where
        Totals net left right = fromMaybe (settledTotals cols i) (IntMap.lookup i found)
        updated = Totals (net + delta) (left + notValue) (right + hatValue)
    sidesNow = pureAdds flow (HashMap.lookupDefault IntMap.empty note moved) rows
    flow :: IntMap Double -> Int -> Double -> Double -> Double -> IntMap Double
    flow found i _ notValue hatValue = enter True i hatValue (enter False i notValue found)
    enter :: Bool -> Int -> Double -> IntMap Double -> IntMap Double
    enter _ _ 0 found = found
    enter side i value found = IntMap.insert code (old + value) found
      where
        code = flowCode side i
        old  = fromMaybe (settledFlow dict settled side i) (IntMap.lookup code found)
    settled = HashMap.lookupDefault noFlow note (flows cols)
    nameAt :: Int -> BasePart b
    nameAt = nameIn dict basesNow

    runs :: Run b
    runs = pureAdds gather (Run HashMap.empty Nothing (-1) NoTouch) rows

    -- Entries of one component usually follow each other, so the map is looked up once per run.
    gather :: Run b
           -> Int
           -> Double
           -> Double
           -> Double
           -> Run b
    gather run@(Run done open before found) i _ _ _
        | i == before = run
        | open == Just part = Run done open i (add found)
        | otherwise = Run others (Just part) i (add previous)
      where
        key      = nameAt i
        part     = partKey proxy key
        others   = closeRun run
        previous = HashMap.lookupDefault NoTouch part others
        add :: Touches b -> Touches b
        add rest = case totalsNow IntMap.! i of
            Totals net left right -> Touch i key net left right rest
    closeRun :: Run b -> HashMap (PartKey b) (Touches b)
    closeRun (Run done open _ found) = maybe done (\part -> HashMap.insert part found done) open

    Placed partsNow groupsNow = case runs of
        Run done (Just key) _ found | HashMap.null done -> place previousViews key found
        _ -> HashMap.foldlWithKey' place previousViews (closeRun runs)
    previousViews = Placed parts groups
    place :: Placed b -> PartKey b -> Touches b -> Placed b
    place (Placed found membership) part new = Placed updated grouped
      where
        entered = HashMap.lookup part found
        updated = HashMap.insert part (touch old new) found
        old = case entered of
            Just before -> before
            Nothing     -> PartChanges Map.empty (viewAt dict netViews part)
                                     (viewAt dict sideViews part)
        grouped = case entered of
            Nothing | partOf dict part < 0
                    -> HashMap.insertWith Set.union (groupOf proxy part)
                                          (Set.singleton part) membership
            _ -> membership

-- * Rebuilding columns

-- | Chunks of each note in posting order, from newest first.
rowsByNote :: Note n => [(n, Chunk)] -> [(n, [Chunk])]
rowsByNote [] = []
rowsByNote found@((note, _) : _)
    | all ((== note) . fst) found = [(note, reverse (map snd found))]
    | otherwise = HashMap.toList $ HashMap.fromListWith (++) [(n, [r]) | (n, r) <- found]

-- | Build the algebra on demand, sharing only the bases and stored rows.
bookOf :: Partition b => V.Vector (BasePart b) -> [Rows] -> Book b
bookOf !bases rows = Book rows expanded
  where
    expanded = algebraOf (V.length bases) (bases V.!) (reverse rows)

-- | The journal, including the recent entries. Versions without any share that of the columns.
-- A journal evaluates the algebra of every note, so the notes with recent entries replace their
-- settled algebras first.
journalOf :: forall n b. (Note n, Partition b) => Ledger n b -> Journal n Double b
journalOf ledger@(Ledger cols new)
    | null pending = settledJournal cols
    | otherwise    = Journal.fromMap (foldl' add (settledAlgebras cols) pending)
  where
    !settled = books cols
    pending  = rowsByNote (recentRows new ++ recentCleared new)
    !size    = knownBases ledger
    !dict    = names cols
    !fresh   = recentBases new
    add :: HashMap n (Alg Double b) -> (n, [Chunk]) -> HashMap n (Alg Double b)
    add found (note, chunks) = LazyMap.insert note (algebraOf size (nameIn dict fresh) rows) found
      where
        old  = maybe [] (reverse . bookRows) (HashMap.lookup note settled)
        rows = old ++ map chunkRows chunks

-- | Add entries to the flows of their notes. The notes share one column of sums, so that a note
-- costs what it holds and not the size of the dictionary.
-- Invariant: sums holds one side of one note. Reset every touched cell to zero
-- before starting another side or note. Only positive amounts enter the sparse vector.
extendFlows :: forall n b. Note n => Dict b -> HashMap n Flow -> [(n, [Chunk])] -> HashMap n Flow
extendFlows _ settled [] = settled
extendFlows dict settled added = runST $ do
    sums <- UM.replicate (dictSize dict) 0
    foldM (extend sums) settled added
  where
    extend :: UM.MVector s Double -> HashMap n Flow -> (n, [Chunk]) -> ST s (HashMap n Flow)
    extend sums done (note, rows) = do
        let Flow left right = HashMap.lookupDefault noFlow note done
        !flow <- Flow <$> side sums False left rows <*> side sums True right rows
        pure $! HashMap.insert note flow done

    side :: UM.MVector s Double
         -> Bool
         -> Sparse
         -> [Chunk]
         -> ST s Sparse
    side sums isHat' (Sparse ids amounts) rows = do
        U.zipWithM_ (\i amount -> UM.write sums (fromIntegral i) amount) ids amounts
        fresh <- newSTRef []
        mapM_ (\r -> forAdds r $ \i _ left right -> do
            let value | isHat'    = right
                      | otherwise = left
            when (value > 0) $ do
                old <- UM.read sums i
                when (old == 0) $ modifySTRef' fresh (fromIntegral i :)
                UM.write sums i $! old + value) rows
        entered <- readSTRef fresh
        everyId <- enter sums ids entered
        now     <- UM.new (U.length everyId)
        U.imapM_ (\k i -> do
            amount <- UM.read sums (fromIntegral i)
            UM.write now k amount
            UM.write sums (fromIntegral i) 0) everyId
        Sparse everyId <$> U.unsafeFreeze now

    -- Insert the new ids in the order of the dictionary: by sorting them, or in one pass over the
    -- dictionary when they are many.
    enter :: forall s. UM.MVector s Double -> U.Vector Int32 -> [Int32] -> ST s (U.Vector Int32)
    enter _ ids [] = pure ids
    enter sums ids entered
        | 8 * count < dictSize dict =
            pure
                $ splice ids
                $ places placeOf ids
                $ sortOn fst [(placeOf i, i) | i <- entered]
        | otherwise = do
            out <- UM.new (U.length ids + count)
            let keep :: Int -> Int32 -> ST s Int
                keep k i = UM.read sums (fromIntegral i) >>= \total ->
                    if total > 0 then UM.write out k i >> pure (k + 1) else pure k
            U.foldM'_ keep (0 :: Int) (dictOrder dict)
            U.unsafeFreeze out
      where count     = length entered
            placeOf :: Int32 -> Int32
            placeOf i = dictPlaces dict U.! fromIntegral i

-- | Move the recent entries and these ones into the columns.
rebuild :: forall n b. (Note n, Partition b)
        => [(n, Chunk)]
        -> [BasePart b]
        -> Ledger n b
        -> Ledger n b
rebuild added new (Ledger ledger before) = Ledger (withMaps ledger
    { names = grown, books = shelved, notes = noteCount
    , nets = netsNow, nots = notsNow, hats = hatsNow, flows = flowsNow }) noRecent
  where
    unknown = IntMap.elems (recentBases before) ++ new
    !grown  = extendDict unknown (names ledger)
    !total  = dictSize grown
    open    = reverse added ++ recentRows before   -- newest first
    pending = open ++ recentCleared before

    -- A larger dictionary replaces the one that unread algebras refer to.
    kept :: HashMap n (Book b)
    kept | null unknown = books ledger
         | otherwise    = HashMap.map (bookOf bases . bookRows) (books ledger)
    bases     = dictBases grown
    entered   = rowsByNote pending
    shelved   = foldl' shelve kept entered
    noteCount = notes ledger + length [n | (n, _) <- entered, not (HashMap.member n kept)]
    shelve :: HashMap n (Book b) -> (n, [Chunk]) -> HashMap n (Book b)
    shelve shelf (n, chunks) = HashMap.insert n book shelf
      where
        earlier = maybe [] bookRows (HashMap.lookup n shelf)
        book    = bookOf bases
                $ foldl' prepend earlier
                $ joinRows (map chunkRows chunks)
        prepend :: [Rows] -> Rows -> [Rows]
        prepend rest !row = row : rest

    -- Invariant: widen a fresh copy of each index, then add oldest first. Every new number has
    -- a pending entry, so its first zero never stands for a missing balance.
    (!netsNow, !notsNow, !hatsNow) = runST $ do
        net   <- widened (nets ledger)
        left  <- widened (nots ledger)
        right <- widened (hats ledger)
        mapM_ (\(_, chunk) -> forAdds chunk $ \i delta l r -> do
            plus net i delta
            when (l > 0) $ plus left i l
            when (r > 0) $ plus right i r) (reverse pending)
        (,,) <$> U.unsafeFreeze net <*> U.unsafeFreeze left <*> U.unsafeFreeze right

    plus :: UM.MVector s Double -> Int -> Double -> ST s ()
    plus column i delta = UM.read column i >>= \old -> UM.write column i $! old + delta

    widened :: U.Vector Double -> ST s (UM.MVector s Double)
    widened column = do
        wide <- UM.replicate total 0
        let prefix = UM.take (U.length column) wide
        U.copy prefix column
        pure wide

    !flowsNow = extendFlows grown (flows ledger) (rowsByNote open)

-- | Merge every buffered posting, if any.
settledLedger :: (Note n, Partition b) => Ledger n b -> Ledger n b
settledLedger ledger
    | recentCount (recent ledger) == 0 = ledger
    | otherwise = rebuild [] [] ledger

-- | Move the recent entries into the columns at the end of a period, where fewer of them suffice.
-- A model often keeps the ledger of every period, and an entry takes far more room as a change.
tidied :: (Note n, Partition b) => Ledger n b -> Ledger n b
tidied ledger@(Ledger _ new)
    | tidyRatio * recentCount new >= rebuildCost ledger 0 = rebuild [] [] ledger
    | otherwise = ledger

-- | Encode a batch against the immutable dictionary and the recent numbers.
encode :: Partition b => Ledger n b -> [Alg Double b] -> Encoded b
encode ledger = encodeAlgebras (knownBases ledger) (idOf ledger)

-- | Restore membership on a new posting, including before a rebuild.
-- Invariant: both exclusion sets are empty on ledgers built by posting alone.
restoreParts :: forall n b. Partition b
             => Ledger n b
             -> [BasePart b]
             -> Chunk
             -> [Chunk]
             -> Ledger n b
restoreParts ledger@(Ledger cols before) new chunk more
    | Set.null absent && Set.null hidden = ledger
    | otherwise = Ledger cols { missingSides  = Set.difference absent touchedParts
                              , missingGroups = Set.difference hidden touchedParts } before
  where
    absent = missingSides cols
    hidden = missingGroups cols
    first  = knownBases ledger
    -- Only a decoded ledger can need this table. Share it across all chunks.
    added  = V.fromList new
    initial = pureAdds include Set.empty chunk
    touchedParts = foldl' (pureAdds include) initial more
    include :: Set (PartKey b)
            -> Int
            -> Double
            -> Double
            -> Double
            -> Set (PartKey b)
    include parts i _ _ _ = Set.insert (partKey (Proxy :: Proxy b) key) parts
      where
        key | i < first = nameIn (names cols) (recentBases before) i
            | otherwise = added V.! (i - first)

-- | Keep the previous changes and the new chunk without retaining the previous ledger.
appendRecent :: forall n b. (Note n, Partition b)
             => n
             -> Chunk
             -> [BasePart b]
             -> Ledger n b
             -> Ledger n b
appendRecent !note chunk new (Ledger cols before@Recent { recentChanges = previous }) =
    Ledger cols before
    { recentCount   = recentCount before + rowCount (chunkRows chunk)
    , recentNew     = recentNew before + length new
    , recentRows    = (note, chunk) : recentRows before
    , recentIds     = foldl' (\ids (i, key) -> HashMap.insert key i ids) (recentIds before) numbered
    , recentBases   = basesNow
    , recentChanges = change cols basesNow previous note chunk }
  where
    first = dictSize (names cols) + recentNew before
    numbered = zip [first ..] new
    !basesNow = foldl' (\found (i, key) -> IntMap.insert i key found) (recentBases before) numbered

-- | Count the settled flows of a note at its first recent entry.
enterNote :: Note n => n -> Ledger n b -> Ledger n b
enterNote note ledger@(Ledger cols before) = case HashMap.lookup note (flows cols) of
    Just (Flow left right) | not (HashSet.member note (recentNotes before)) -> Ledger cols before
        { recentNotes = HashSet.insert note (recentNotes before)
        , recentFlows = recentFlows before + count left + count right }
    _ -> ledger
  where
    count :: Sparse -> Int
    count = U.length . sparseIds

-- | Charge rebuilds to the accumulated terms, including every term in a tree batch.
appendChunk :: (Note n, Partition b)
            => n
            -> Chunk
            -> [BasePart b]
            -> Ledger n b
            -> Ledger n b
appendChunk note chunk new original
    | count == 0                = original
    | 4 * pending < cost        = appendRecent note chunk new ledger
    | otherwise                 = rebuild [(note, chunk)] new ledger
  where
    count   = rowCount (chunkRows chunk)
    ledger  = enterNote note (restoreParts original new chunk [])
    pending = recentCount (recent ledger) + count
    cost    = rebuildCost ledger (length new)

-- | Append the original terms in order. Test the rebuild threshold once
-- for the whole batch, so each new number has a term when the dictionary grows.
append :: forall n b. (Note n, Partition b) => n -> Encoded b -> Ledger n b -> Ledger n b
append _ (Encoded [] _ _) ledger = ledger
append note (Encoded [rows] bases _) ledger =
    appendChunk note (Sequential rows) (baseList bases) ledger
append note (Encoded rows@(front : rest) bases _) original
    | 4 * pending >= cost = rebuild [(note, chunk) | chunk <- first : more] new restored
    | otherwise = foldl' add (appendRecent note first new restored) more
  where
    new      = baseList bases
    first    = Sequential front
    more     = map Sequential rest
    restored = enterNote note (restoreParts original new first more)
    pending  = recentCount (recent original) + sum (map rowCount rows)
    cost     = rebuildCost restored (length new)
    add :: Ledger n b -> Chunk -> Ledger n b
    add ledger chunk = appendRecent note chunk [] ledger

-- | Compute a single fixed tree over all posting positions, including empty ones.
appendTree :: (Note n, Partition b)
           => Int
           -> n
           -> Encoded b
           -> Ledger n b
           -> Ledger n b
appendTree _ _ (Encoded [] _ _) ledger = ledger
appendTree count note encoded@(Encoded _ bases _) ledger = appendChunk note chunk new ledger
  where
    new = baseList bases
    chunk = Entries.grouped count (knownBases ledger + length new) encoded

-- | Forget flows without replaying the earlier chunks into a later period. Unread changes refer
-- to the columns with those flows, so the changes are evaluated here.
forgetFlows :: (Note n, Partition b) => Ledger n b -> Ledger n b
forgetFlows ledger@(Ledger cols before)
    | HashMap.null (flows cols) && null (recentRows before) = ledger
    | otherwise = recentChanges (recent cleared) `seq` cleared
  where
    cleared = tidied $ Ledger cols { flows = HashMap.empty } before
        { recentNotes   = HashSet.empty
        , recentFlows   = 0
        , recentRows    = []
        , recentCleared = recentRows before ++ recentCleared before
        , recentChanges = (recentChanges before) { changedFlows = HashMap.empty } }

-- * Carryover

-- | Drop the bases without a net, a side total, or a flow once they exceed a quarter of the
-- dictionary. The others keep their relative order.
-- Invariant: the side totals were just summed from the entries, so a base with an entry has one.
compact :: forall n b. (Note n, Partition b) => Columns n b -> Columns n b
compact ledger
    | size - count <= size `div` 4 = ledger
    | otherwise = ledger
        { names = compacted
        , books = HashMap.map renumber (books ledger)
        , nets = select (nets ledger), nots = select (nots ledger), hats = select (hats ledger)
        , flows = HashMap.map renameFlow (flows ledger) }
  where
    size = U.length (nets ledger)
    renumber :: Book b -> Book b
    renumber book = bookOf bases
                  $ reverse
                  $ foldl' rewrite [] (bookRows book)
    rewrite :: [Rows] -> Rows -> [Rows]
    rewrite rest row = let !updated = renameRows translate row in updated : rest
    translate :: Word32 -> Word32
    translate = fromIntegral . rename . fromIntegral
    renameFlow :: Flow -> Flow
    renameFlow (Flow left right) = Flow (renamedIds left) (renamedIds right)

    -- Invariant: a live number occurs in a balance, a positive side total, or a flow.
    retained :: Double -> Double -> Double -> Bool
    retained net left right = present net || left > 0 || right > 0
    alive = runST markFlows
    markFlows :: forall s. ST s (U.Vector Bool)
    markFlows = do
        flags <- UM.new size
        U.imapM_ (\i net -> UM.write flags i $!
            retained net (nots ledger U.! i) (hats ledger U.! i)) (nets ledger)
        let mark :: Int32 -> ST s ()
            mark i = UM.write flags (fromIntegral i) True
            visit :: Flow -> ST s ()
            visit (Flow left right) = do
                U.mapM_ mark (sparseIds left)
                U.mapM_ mark (sparseIds right)
        mapM_ visit (flows ledger)
        U.unsafeFreeze flags
    -- Count first so a ledger below the threshold needs no list of live ids.
    count = U.foldl' (\n flag -> if flag then n + 1 else n) 0 alive
    live  = U.findIndices id alive
    compacted = compactDict (names ledger) alive live rename
    bases     = dictBases compacted
    renamedIds :: Sparse -> Sparse
    renamedIds (Sparse ids amounts) = Sparse (U.map rename ids) amounts
    select :: U.Vector Double -> U.Vector Double
    select column = U.map (column U.!) live
    renamed = U.prescanl' (\n flag -> if flag then n + 1 else n) 0 alive :: U.Vector Int32
    rename :: Int32 -> Int32
    rename i = renamed U.! fromIntegral i

-- | Replace expired notes by one carried entry per base. Under closing, a base absent from
-- the net index and from the window gets none. Nothing if a rounded sum is infinite.
carry :: forall n b. (Note n, Partition b)
      => Bool
      -> (n -> Bool)
      -> n
      -> Ledger n b
      -> Maybe (Ledger n b)
carry closing expired carryNote unsettled
    | overflow  = Nothing
    | otherwise = Just (Ledger final noRecent)
  where
    final = withMaps (compact result)
    result = ledger
        { books        = recorded
        , notes        = HashMap.size recorded
        , nets         = open
        , nots         = leftNow
        , hats         = rightNow
        , missingSides = Set.filter stillMissing (missingSides ledger) }
    stillMissing :: PartKey b -> Bool
    stillMissing key = all (empty . snd) (basesIn dict (rangeOf dict key))
      where
        dict = names ledger
        empty :: Int -> Bool
        empty i = leftNow U.! i == 0 && rightNow U.! i == 0
    Ledger ledger _ = settledLedger unsettled
    size   = U.length (nets ledger)
    bases  = dictBases (names ledger)
    rowsOf :: HashMap n (Book b) -> [Rows]
    rowsOf = concatMap bookRows . HashMap.elems
    old    = rowsOf $ HashMap.filterWithKey (\note _ -> expired note) (books ledger)
    kept   = HashMap.filterWithKey (\note _ -> not (expired note)) (books ledger)
    open   = U.map (\net -> if net == 0 then -0.0 else net) (nets ledger)

    inWindow :: U.Vector Bool
    inWindow | closing = runST $ do
                 -- Invariant: mark only entries retained in the window, before carry.
                 seen <- UM.replicate size False
                 mapM_ (\rows -> forRows rows (\i _ _ -> UM.write seen i True)) (rowsOf kept)
                 U.unsafeFreeze seen
             | otherwise = U.empty

    -- Check overflow even for entries that closing will drop.
    summed :: U.Vector (Word32, Double)
    summed = U.map roundedEntry
           $ dictOrder
           $ names ledger
      where
        (left, right) = exactSides size old
        roundedEntry :: Int32 -> (Word32, Double)
        roundedEntry number = case signAccum total of
            Just EQ -> (code, 0)
            Just LT -> (code .|. 1, roundAccum (negateAccum total))
            _       -> (code, roundAccum total)
          where
            i     = fromIntegral number
            code  = fromIntegral number `shiftL` 2
            total = mergeAccum (left V.! i) (negateAccum (right V.! i))

    carried :: Rows
    carried = Rows (U.force codes) (U.force values)
      where
        (codes, values) = U.unzip (U.filter keep summed)
        keep :: (Word32, Double) -> Bool
        keep (code, value) = value > 0 && (not closing || present (open U.! i) || inWindow U.! i)
          where i = fromIntegral (code `shiftR` 2)

    recorded | rowCount carried == 0 = kept
             | otherwise = HashMap.insert carryNote combined kept
    combined = bookOf bases (carried : retained)
    retained = maybe [] bookRows (HashMap.lookup carryNote kept)

    (leftNow, rightNow) = (rounded left, rounded right)
      where (left, right) = exactSides size (rowsOf recorded)
            rounded :: V.Vector (Accum Double) -> U.Vector Double
            rounded sums = U.generate size (roundAccum . (sums V.!))
    overflow = U.any (isInfinite . snd) summed
            || U.any isInfinite leftNow || U.any isInfinite rightNow
