{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | The reference executable writes full observations. The candidate reads them
-- without sorting, hashing, or decoding through the checked posting boundary.
module BarResult (Reference(..), observe, member, bytes, compareIndexGroups, synthetic) where

import Control.Monad (forM_, unless)
import qualified Data.Binary as Binary
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.HashMap.Strict as HashMap
import Data.List (sort)
import qualified Data.Text as Text
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass)
import ExchangeAlgebra.Algebra ( Alg
                               , Element(wildcard)
                               , Hat(..)
                               , HatBase(..)
                               , (.@)
                               , (.+)
                               )
import qualified ExchangeAlgebra.Algebra as EA
import qualified ExchangeAlgebra.Algebra.Core.Columnar as C
import qualified ExchangeAlgebra.Algebra.Core.Representation as Core
import System.Exit (die)
import System.FilePath ((</>))

-- | Directory containing the reference executable's observations.
data Reference = Record FilePath | Compare FilePath

-- | Compare the result and its public operations at exact and wildcard bases.
observe :: forall v b. (ExBaseClass b, EA.HatVal v, Binary.Binary v, Binary.Binary b,
                        Binary.Binary (EA.BasePart b))
        => Reference
        -> String
        -> b
        -> b
        -> Alg v b
        -> IO ()
observe reference name exact patternBase result = do
    member reference name "bar" result
    member reference name "append" (result .+ 3 .@ exact)
    member reference name "prepend" (3 .@ exact .+ result)
    member reference name "project" (EA.proj [patternBase] result)
    member reference name "project-exact" (EA.proj [exact] result)
    member reference name "bar-again" (EA.bar result)
    member reference name "hat" ((EA..^) result)
    case closingEntries result of
        Left err -> bytes reference name "closing-status" (Binary.encode (show err))
        Right entries -> bytes reference name "closing-status" (Binary.encode ("Right" :: String))
                      >> member reference name "closing" entries

-- | Record or compare the complete byte stream for a named observation.
bytes :: Reference -> String -> String -> Bytes.ByteString -> IO ()
bytes reference name field actual = case reference of
    Record dir -> Bytes.writeFile (dir </> name ++ "." ++ field) actual
    Compare dir -> do
        expected <- Bytes.readFile (dir </> name ++ "." ++ field)
        unless (actual == expected) (die (name ++ " differs in " ++ field))

-- | Compare S2 observations with a base executable whose group order
-- depends on storage. Only these five records may permute whole groups.
compareIndexGroups :: FilePath -> String -> Bytes.ByteString -> IO ()
compareIndexGroups dir field actual
    | field `notElem` variableOrder = bytes (Compare dir) "index" field actual
    | otherwise = do
        expected <- Bytes.readFile (dir </> "index." ++ field)
        unless (actual == expected) $ do
            left <- canonical expected
            right <- canonical actual
            unless (left == right) (die ("index differs within groups in " ++ field))
            putStrLn ("[ORDER] " ++ field)
  where
    variableOrder = "tuple-1-rows-one" : ["tuple-" ++ show n ++ "-rows-all" | n <- [1,100,128,512 :: Int]]
    canonical stream = case Binary.decodeOrFail stream of
        Right (rest, _, (scalars :: (Double,Double), groups :: [[Double]]))
            | Bytes.null rest -> pure (Binary.encode scalars, sort (map Binary.encode groups))
        _ -> die ("invalid group observation in " ++ field)

-- | Check both sides of every base along with the externally visible term order.
member :: (EA.HatVal v, EA.HatBaseClass b, Binary.Binary v, Binary.Binary b,
           Binary.Binary (EA.BasePart b)) => Reference -> String -> String -> Alg v b -> IO ()
member reference name field actual = do
    let pairs = Core.foldPairs (\acc k p -> (k,p) : acc) [] actual
        file :: FilePath -> FilePath
        file dir = dir </> name ++ "." ++ field ++ ".pairs"
    case reference of
        Record dir -> Binary.encodeFile (file dir) pairs
        Compare dir -> do
            stored <- Binary.decodeFile (file dir)
            let expected = case stored of
                    [] -> Core.Zero
                    _ -> Core.linerFromMap (HashMap.fromList stored)
            unless (expected == actual && actual == expected) $
                die (name ++ " differs in == for " ++ field)
    bytes reference name (field ++ ".binary") (Binary.encode actual)
    bytes reference name (field ++ ".list") (Binary.encode (EA.toList actual))
    bytes reference name (field ++ ".show") (Binary.encode (show actual))
    bytes reference name (field ++ ".norm") (Binary.encode (EA.norm actual))

-- | Each fixture checks the input term stream and its independently specified
-- residuals, including the order within each side of the retained invalid pair.
synthetic :: Reference -> IO ()
synthetic reference = forM_ fixtures $ \(name, input, expected) -> do
    let algebra = EA.sigma input singleton
        residual = EA.bar algebra
        actualRows = concatMap (reverse . C.foldBatchEntries (\xs h bp v -> (v,h :< bp) : xs) [])
            (Core.columnarBatches algebra)
    unless (actualRows == input && length input > 1) (die (name ++ ": input fixture"))
    unless (residual == EA.fromList (map singleton expected)) (die (name ++ ": residuals"))
    unless (EA.isZero residual == null expected) (die (name ++ ": zero constructor"))
    observe reference name (basis Not 1) (HatNot :< (Sales, wildcard)) residual
  where
    singleton :: (Double, HatBase (AccountTitles, Text.Text))
              -> Alg Double (HatBase (AccountTitles, Text.Text))
    singleton (v,b)
        | isInfinite v = Core.Single v b
        | otherwise = v .@ b
    basis :: Hat -> Int -> HatBase (AccountTitles, Text.Text)
    basis h i = h :< (Sales, Text.pack (show i))
    allBases = [(fromIntegral i, basis (if odd i then Not else Hat) i) | i <- [1..128]]
    otherBases = drop 1 allBases
    n = basis Not 1
    h = basis Hat 1
    missing = Not :< (Sales, wildcard)
    large = 2 ** 53 :: Double
    fixtures =
        [ ("survive", allBases, allBases)
        , ("cancel", [(9,n),(9,h)], [])
        , ("repeated", [(3,n),(4,h),(11,n),(2,h)] ++ otherBases, (8,n) : otherBases)
        , ("wildcard", (5,missing) : allBases, (5,missing) : allBases)
        , ("one", [(2,basis Not 2),(2,basis Hat 2),(7,n)], [(7,n)])
        , ("round", [(large,n),(1,n),(large,h)] ++ otherBases, (1,n) : otherBases)
        , ("nonfinite", [(4,n),(2,h),(1/0,n),(3,h),(5,n)] ++ otherBases,
                        [(4,n),(1/0,n),(5,n),(2,h),(3,h)] ++ otherBases)
        ]
