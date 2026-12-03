{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Write one tab-separated record per observed field. A record's key locates
-- the term, result, note, and field. Grouped fields keep each side's term order.
module Observe
    ( digestLedger
    , observeAlg
    , observeJournal
    , observeValue
    ) where

import Control.Monad (replicateM, unless)
import qualified Data.Binary as Binary
import qualified Data.Binary.Get as Get
import qualified Data.ByteString.Lazy as Bytes
import Data.Bits (xor)
import qualified Data.HashMap.Strict as HashMap
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word64)
import qualified ExchangeAlgebra.Algebra as EA
import ExchangeAlgebra.Algebra.Core.Representation (Pair)
import qualified ExchangeAlgebra.Journal as EJ
import System.Exit (die)
import Text.Printf (printf)

type Groups b v = Map.Map b [v]

groupFold :: (EA.HatVal v, EA.HatBaseClass b) => EA.Alg v b -> Groups b v
groupFold = Map.map reverse . EA.foldEntries insertReversed Map.empty
  where
    insertReversed groups value basis = Map.insertWith (++) basis [value] groups

groupList :: (EA.HatVal v, EA.HatBaseClass b) => EA.Alg v b -> Groups b v
groupList algebra = foldr insertPosting Map.empty (EA.toList algebra)
  where
    insertPosting (value EA.:@ basis) = Map.insertWith (++) basis [value]
    insertPosting _ = error "toList returned a non-singleton posting"

hashBytes :: Bytes.ByteString -> String
hashBytes = printf "%016x" . Bytes.foldl' step (14695981039346656037 :: Word64)
  where
    step acc byte = (acc `xor` fromIntegral byte) * 1099511628211

-- | Hash note, fully oriented basis, then ordered values, with binary framing.
digestLedger :: (EJ.Note n, EA.HatVal v, EA.HatBaseClass b, Binary.Binary v, Binary.Binary b)
             => EJ.Journal n v b -> String
digestLedger = hashBytes . Binary.encode . map groupNote . sortOn fst
             . HashMap.toList . EJ.toMap
  where
    groupNote (note, alg) = (show note, Map.toAscList (groupFold alg))

hexBytes :: Bytes.ByteString -> String
hexBytes = concatMap (printf "%02x") . Bytes.unpack

record :: String -> String -> String -> IO ()
record location field value = putStrLn (location ++ "\t" ++ field ++ "\t" ++ value)

observeValue :: Show a => String -> String -> a -> IO ()
observeValue location field = record location field . show

observeJournal :: ( EJ.Note n, EA.HatVal v, EA.HatBaseClass b
                  , Binary.Binary v, Binary.Binary b, Binary.Binary (EA.BasePart b))
               => String -> EJ.Journal n v b -> IO ()
observeJournal location journal = do
    observeValue location "norm" (EA.norm journal)
    observeValue location "notes" (map (show . fst) notes)
    mapM_ observeNote notes
  where
    notes = sortOn fst (HashMap.toList (EJ.toMap journal))
    observeNote (note, alg) = observeAlg (location ++ "/note/" ++ show note) alg

observeAlg :: forall b v. ( EA.HatVal v, EA.HatBaseClass b
                          , Binary.Binary v, Binary.Binary b, Binary.Binary (EA.BasePart b))
           => String -> EA.Alg v b -> IO ()
observeAlg location algebra = do
    -- toList prepends while foldEntries visits each side's sequence forwards.
    -- Compare each stream independently to its matching develop observation.
    decoded <- decodeComplete (Binary.get :: Get.Get (EA.Alg v b)) wire
    unless (Binary.encode (Map.toAscList (groupList decoded)) == Binary.encode listed) $
        die (location ++ ": decoded Binary postings differ from toList")
    canonical <- decodeComplete (wirePayload (Proxy :: Proxy (v, b)) wire) wire
    record location "toList" (renderGroups listed)
    record location "foldEntries" (renderGroups folded)
    record location "binary-hash" (hashBytes wire)
    record location "binary-entries" (show canonical)
    record location "show-hash" (hashBytes (Bytes.fromStrict (Text.encodeUtf8 rendered)))
    observeValue location "norm" (EA.norm algebra)
  where
    listed = Map.toAscList (groupList algebra)
    folded = Map.toAscList (groupFold algebra)
    rendered = Text.pack (show algebra)
    wire = Binary.encode algebra
    renderGroups groups = show
        [(show basis, hexBytes (Binary.encode basis), map renderValue values)
        | (basis, values) <- groups]
    renderValue value = (show value, hexBytes (Binary.encode value))

decodeComplete :: Get.Get a -> Bytes.ByteString -> IO a
decodeComplete parser bytes = case Get.runGetOrFail parser bytes of
    Left (_, _, reason) -> die ("Invalid Binary observation: " ++ reason)
    Right (rest, _, result)
        | Bytes.null rest -> pure result
        | otherwise -> die "Trailing bytes in Binary observation"

-- Keep the exact tag/count bytes and raw encoded entry slices. Only the order
-- of entire map entries is canonicalized, so changes to an encoded value,
-- side, basis, or count cannot be hidden by decoding and re-encoding.
wirePayload :: forall v b. ( EA.HatBaseClass b, Binary.Binary v
                           , Binary.Binary b, Binary.Binary (EA.BasePart b))
            => Proxy (v, b) -> Bytes.ByteString -> Get.Get (String, [String])
wirePayload _ wire = do
    tag <- Binary.get :: Get.Get Int
    case tag of
        0 -> pure (hexBytes wire, [])
        1 -> do
            _ <- Binary.get :: Get.Get v
            _ <- Binary.get :: Get.Get b
            pure (hexBytes wire, [])
        2 -> do
            count <- Binary.get :: Get.Get Int
            unless (count > 0) (fail "nonpositive map-entry count")
            headerLength <- Get.bytesRead
            entries <- replicateM count getEntry
            pure (hexBytes (Bytes.take headerLength wire), map snd (sortOn fst entries))
        _ -> fail ("unknown algebra tag " ++ show tag)
  where
    getEntry :: Get.Get (EA.BasePart b, String)
    getEntry = do
        start <- Get.bytesRead
        basis <- Binary.get
        _     <- Binary.get :: Get.Get (Pair v)
        end   <- Get.bytesRead
        pure (basis, hexBytes (Bytes.take (end - start) (Bytes.drop start wire)))
