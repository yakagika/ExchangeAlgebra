{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wall #-}

-- | Compare selective folds with ordinary, uncompressed ledgers.
module Journal.FusionSpec (runTests) where

import Control.Exception (ErrorCall, IOException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.HashMap.Strict as HashMap
import Data.Text (Text, pack)
import qualified ExchangeAlgebra.Algebra as A
import ExchangeAlgebra.Algebra (Hat(..), HatBase(..), (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal, MoneyDouble)
import qualified ExchangeAlgebra.Journal as J
import qualified ExchangeAlgebra.Journal.Internal as Q
import GHC.Float (castDoubleToWord64)
import qualified ExchangeAlgebra.Algebra.Stream as AStream
import qualified ExchangeAlgebra.Journal.Stream as JStream

type B = HatBase (Text, Text)
type Row v = (Int, [(v, B)])

check :: Bool -> String -> IO ()
check ok message = unless ok (fail message)

algebra :: A.HatVal v => Row v -> A.Alg v B
algebra = List.foldl' (\a (v,b) -> a .+ v .@ b) A.Zero . snd

journal :: A.HatVal v => Row v -> J.Journal Int v B
journal x = algebra x J..| fst x

key :: B
key = Not :< (pack "A", pack "0")

checkRows :: A.HatVal v => String -> [Row v] -> IO ()
checkRows label rows = do
    let j = J.sigma rows journal
        requests = Q.pair Q.norm (Q.pair Q.bar (Q.collect Q.everything))
        (total,(residual,allEntries)) = Q.run rows id requests
        reference = (A.norm j,(A.bar (J.toAlg j),J.toMap j))
        materialized (v,(r,book)) = (v,(r,J.toMap book))
        single = A.sigma rows algebra
        (v1,(r1,as)) = Q.runAlg rows algebra
            (Q.pair Q.norm (Q.pair Q.bar (Q.collectAlg Q.everything)))
    -- Compare sequences directly, not just ledger equality or the net.
    let traceAlg = A.foldEntries (\m v b -> Map.insertWith (++) b [v] m) Map.empty
        traceJournal value = HashMap.map traceAlg (J.toMap value)
        (_,(_,adapted)) = Q.runJournal rows journal requests
    check (traceJournal allEntries == traceJournal j &&
           traceJournal adapted == traceJournal j &&
           traceAlg as == traceAlg single &&
           traceAlg (Q.run rows id (Q.collectAlg Q.everything)) == traceAlg single)
           (label ++ " per-side sequences")
    check (materialized (total,(residual,allEntries)) == reference) (label ++ " raw")
    check (materialized (Q.runJournal rows journal requests) == reference) (label ++ " journal")
    check (v1 == A.norm single && r1 == A.bar single && as == single) (label ++ " algebra")
    let wildcard = HatNot :< (A.wildcard,pack "0")
        choose sel = J.toMap (Q.run rows id (Q.collect sel))
        patterns = [key,wildcard,key]
    let (aTotal, aNet, projected) = AStream.sigma rows algebra $ do
            t  <- AStream.norm
            r  <- AStream.bar
            ps <- AStream.proj patterns
            pure (t, r, ps)
        (jTotal, jNet, kept, bases) = JStream.sigma rows journal $ do
            t  <- JStream.norm
            r  <- JStream.bar
            ns <- JStream.projWithNote [0,2,0]
            bs <- JStream.projWithBase patterns
            pure (t, r, ns, bs)
    check (aTotal == A.norm single && aNet == A.bar single &&
           traceAlg projected == traceAlg (A.proj patterns single)) (label ++ " algebra stream")
    check (jTotal == J.norm j && traceJournal jNet == traceJournal (J.bar j) &&
           traceJournal kept == traceJournal (J.projWithNote [0,2,0] j) &&
           traceJournal bases == traceJournal (J.projWithBase patterns j)) (label ++ " journal stream")
    forM_ [[], [0], [2,0,2], [-1], [-1,2]] $ \notes -> do
        check (traceJournal (JStream.sigma rows journal (JStream.projWithNote notes)) ==
               traceJournal (J.projWithNote notes j)) (label ++ " stream notes")
        check (choose (Q.withNote notes) == J.toMap (J.projWithNote notes j)) (label ++ " notes")
        forM_ [[], [key], patterns, [Hat :< (pack "A",A.wildcard)],
               [Not :< (A.wildcard,A.wildcard)]] $ \bs -> do
            let q = Q.withNoteBase notes bs
                selected = J.projWithNoteBase notes bs j
                collected = Q.run rows id (Q.collect q)
            check (traceJournal (JStream.sigma rows journal (JStream.projWithNoteBase notes bs)) ==
                   traceJournal selected) (label ++ " combined stream projection")
            check (J.toMap collected == J.toMap selected &&
                   traceJournal collected == traceJournal selected) (label ++ " combined")
            check (Q.run rows id (Q.normOf q) == A.norm selected) (label ++ " selected norm")
    check (choose (Q.withBase patterns) == J.toMap (J.projWithBase patterns j)) (label ++ " bases")
    check (Q.run rows id (Q.pair Q.bar Q.bar) == (residual,residual)) (label ++ " paired bar")

matrix :: forall v. A.HatVal v => String -> [v] -> IO ()
matrix name vs = do
    checkRows (name ++ " empty") ([] :: [Row v])
    checkRows (name ++ " singleton") [(0,[(last vs,key)])]
    forM_ [1..250] $ \seed -> checkRows (name ++ show seed) (generate seed)
  where
    generate seed =
        [(mod i 4,[(vs !! mod (i*7+k+seed) (length vs),
              (if even (i+k+seed) then Hat else Not) :<
              (if mod k 5 == 0 then A.wildcard else pack "A",pack (show (mod k 3))))
            | k <- [1..mod (i*seed+3) 12]]) | i <- [0..mod seed 21]]

runTests :: IO ()
runTests = do
    streamLaws
    matrix "Double" ([0,1,2,3,0.01,0.1,1e-12,2^(53::Int),1e100] :: [Double])
    matrix "MoneyDouble" ([0,1,2,3,0.01,0.1,1e-12,2^(53::Int),1e100] :: [MoneyDouble])
    matrix "MoneyDecimal" ([0,1,2,3,0.01,0.1,1.2,124.45] :: [MoneyDecimal])
    let h = Hat :< (pack "A",pack "0")
        rows = [(1,[(7,key),(0,key),(3,key)]),(2,[(4,h)]),(2,[(6,h)])] :: [Row Double]
    checkRows "full cancellation" rows
    let blank = Not :< (A.wildcard, pack "0")
        overlapping = [(0,[(1,blank),(2,key),(3,key),(2,key),(4,h)]),
                       (0,[(7,key),(8,blank)])] :: [Row Double]
        amounts = reverse . A.foldEntries (\vs v _ -> v:vs) []
        concrete = Q.withBase [key,key]
        broad = Q.withBase [Not :< (A.wildcard,pack "0"),key]
    checkRows "overlap" overlapping
    check (amounts (Q.run overlapping id (Q.collectAlg concrete)) == [2,3,2,7])
        "concrete query must not match a stored wildcard"
    check (amounts (A.proj [blank] (Q.run overlapping id (Q.collectAlg broad))) ==
           amounts (A.proj [blank] (A.sigma overlapping algebra))) "wildcard overlap"
    check (amounts (Q.run overlapping id (Q.collectAlg (Q.withBase [h]))) == [4])
        "only the queried side"
    calls <- newIORef []
    writes <- newIORef []
    let make i = modifyIORef' calls (i:) >> pure (rows !! i)
        sink n v b = modifyIORef' writes ((n,v,b):)
    (gross,net) <- Q.runWith [0,1,2] make (Q.pair Q.norm Q.bar) (Q.withNote [1]) sink
    seen <- reverse <$> readIORef calls
    saved <- reverse <$> readIORef writes
    check (gross == 20 && net == A.Zero && seen == [0,1,2] &&
           saved == [(1,7,key),(1,3,key)]) "call count/selection/order"
    count <- newIORef (0 :: Int)
    let counted x = modifyIORef' count (+1) >> pure x
    constant <- Q.runWith rows counted (pure True) Q.everything (\_ _ _ -> pure ())
    callCount <- readIORef count
    check (constant && callCount == length rows) "constant request skipped generator effects"
    let rejected = Q.collect (Q.withNote [0::Int])
    forM_ [(-1,key),(1/0,key),(0/0,key),(0,HatNot :< (pack "A",pack "0"))] $ \bad -> do
        result <- try (evaluate (Q.run [(2,[bad] :: [(Double,B)])] id rejected))
        case result of
            Left (_ :: ErrorCall) -> pure ()
            Right _ -> fail "invalid unselected posting"
    -- An earlier cancellation may round an exact finite sum to infinity.
    -- Stored rows are checked again even for an empty selection.
    let overflow = A.bar (1e308 .@ key .+ 1e308 .@ key) :: A.Alg Double B
        stored = overflow J..| (2 :: Int)
    check (any isInfinite (amounts overflow)) "expected an overflowing residual"
    forM_ [AStream.sigma [overflow] id AStream.norm,
           AStream.sigma [overflow] id (pure 0),
           JStream.sigma [stored] id (J.norm <$> JStream.projWithNote [1]),
           Q.runAlg [overflow] id Q.norm,
           Q.runJournal [stored] id (Q.normOf (Q.withNote []))] $ \total -> do
        result <- try (evaluate total)
        case result of
            Left (_ :: ErrorCall) -> pure ()
            Right _ -> fail "accepted a non-finite stored posting"
    stopped <- newIORef []
    failed <- try (Q.runWith rows pure Q.norm Q.everything $ \_ v _ -> do
        modifyIORef' stopped (v:)
        if v == 3 then fail "sink" else pure ())
    before <- readIORef stopped
    case failed of
        Left (_ :: IOException) -> check (before == [3,7]) "sink failure order"
        Right _ -> fail "swallowed sink exception"
    prior <- newIORef []
    let broken = [(0,[(1,key),(-1,key),(2,key)])] :: [Row Double]
    invalid <- try (Q.runWith broken pure (Q.pair Q.bar (Q.collect Q.everything))
                     Q.everything (\_ v _ -> modifyIORef' prior (v:)))
    completed <- readIORef prior
    case invalid of
        Left (_ :: ErrorCall) -> check (completed == [1]) "invalid term callback"
        Right _ -> fail "invalid amount after a valid one"
    putStrLn "Selective postings: 750 cases and edge cases passed"

-- | Compare observations of the applicative laws and check that requests
-- can combine results after a scan without rerunning the generator.
streamLaws :: IO ()
streamLaws = do
    let h = A.revHat key
        xs = [7 .@ key, 3 .@ key, 4 .@ h] :: [A.Alg Double B]
        run :: AStream.Query Double B a -> a
        run = AStream.sigma xs id
        t = AStream.norm
        u = (+) <$> t
        v = (*) <$> (A.norm <$> AStream.bar)
        sides = AStream.proj [key, h]
    check (run (fmap id sides) == run sides &&
           run (fmap ((+1) . A.norm) sides) == run (fmap (+1) (fmap A.norm sides))) "functor laws"
    check (run (pure id <*> t) == run t &&
           run (pure (+1) <*> pure (3::Double)) == run (pure 4) &&
           run (u <*> pure 2) == run (pure ($ 2) <*> u) &&
           run (pure (.) <*> u <*> v <*> t) == run (u <*> (v <*> t))) "applicative laws"
    check (run (pure (const True) <*> pure (error "unused" :: Double))) "forced unused pure result"
    check (run ((,) <$> AStream.bar <*> AStream.bar) == (6 .@ key, 6 .@ key)) "repeated bar"
    check (run (AStream.proj []) == A.Zero) "empty algebra projection"
    let one = HashMap.singleton (1::Int)
        layer = J.mkJournal (one (7 .@ key)) (one (3 .@ key .+ 4 .@ h))
        other = (5 .@ key J..| (2::Int)) .+ (11 .@ h J..| 3)
        input = [layer, other] :: [J.Journal Int Double B]
        reference = J.sigma input id
        (gross, net, chosen) = JStream.sigma input id $ do
            total <- JStream.norm
            balance <- JStream.bar
            entries <- JStream.projWithNote [1,2]
            pure (total, balance, J.projWithNote [if total > 20 then 1 else 2] entries)
        traceJ = HashMap.map (A.foldEntries (\m x b -> Map.insertWith (++) b [x] m) Map.empty) . J.toMap
    check (gross == 30 && HashMap.null (J.toMap net) &&
           traceJ chosen == traceJ (J.projWithNote [1] reference)) "two layers and multiple notes"
    forM_ (List.permutations [2^(53::Int), 1, 0.1, 0.2 :: Double]) $ \values -> do
        let make x = x .@ (if x == 0.1 then h else key)
            makeJ x = make x J..| (if x == 1 then 1 else 2 :: Int)
            a = A.sigma values make
            j = J.sigma values makeJ
            (g,b) = AStream.sigma values make ((,) <$> AStream.norm <*> AStream.bar)
            (gj,bj) = JStream.sigma values makeJ ((,) <$> JStream.norm <*> JStream.bar)
            bits = castDoubleToWord64
            amounts = A.foldEntries (\m x k -> Map.insertWith (++) k [bits x] m) Map.empty
        check (bits g == bits (A.norm a) && amounts b == amounts (A.bar a) &&
               bits gj == bits (J.norm j) &&
               HashMap.map amounts (J.toMap bj) == HashMap.map amounts (J.toMap (J.bar j)))
               "binary64 totals and balances"
