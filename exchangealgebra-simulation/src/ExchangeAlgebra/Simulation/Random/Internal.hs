{-# LANGUAGE CPP #-}
{-# LANGUAGE NumericUnderscores #-}

-- | Versioned derivation of random generators (@deriveGen-v2@): every
-- definition behind "ExchangeAlgebra.Simulation.Random", including the derivation's helpers that
-- the evaluator, the context, and the tests use. Exposed, but not a stable interface for the six
-- derivation helpers: they may change with the version of the derivation; a model imports
-- "ExchangeAlgebra.Simulation.Random". The five names "ExchangeAlgebra.Simulation.Random"
-- re-exports keep its guarantees (types, laws, instances).
--
-- Layer: generic foundation, next to @ExchangeAlgebra.Simulation.Types.Foundation@ (whose
-- coordinates t'TermIx', t'AgentIx', and 'ExchangeAlgebra.Simulation.Types.slotIndex' it reads).
-- The evaluator ("ExchangeAlgebra.Simulation.Eval") derives every callback's generator here,
-- "ExchangeAlgebra.Simulation.Context" derives the named draws through
-- "ExchangeAlgebra.Simulation.Random", and a model's input boundary calls 'setupGenerator'.
--
-- Reproducibility: the derivation is deterministic and uses only 'Word64' arithmetic, wrapping at
-- @2^64@, over the coordinates read as integers modulo @2^64@ and over the UTF-8 bytes of the
-- label, counted in 'Word64'. It depends neither on the word size of the machine nor on the
-- version of @hashable@. The generator a key seeds is @random@'s t'StdGen' over @splitmix@'s
-- @mkSMGen@, with the package versions fixed by the build. Distinct inputs can share a 64-bit
-- key. The test suite checks for collisions on finite sets. The derivation assumes statistical
-- independence of different streams.
--
-- All functions are total on finite inputs and report no failures.
--
-- Reading order: the names and seeds, then 'labelWords', 'coordinateKey', and
-- 'seededGenerator', then 'labelledGenerator' and 'setupGenerator'.
module ExchangeAlgebra.Simulation.Random.Internal
  ( -- * Names and seeds
    Label
  , Seed
  , Stream
    -- * The derivation
  , DerivationKey
  , labelWords
  , coordinateKey
  , seededGenerator
  , labelledGenerator
    -- * Generators of the input boundary
  , setupGenerator
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Text (Text)
import Data.Bits ( shiftL
                 , shiftR
                 , xor
                 , (.|.) )
import qualified Data.ByteString as ByteString
import qualified Data.Text.Encoding as Text
import Data.Word (Word64, Word8)
import System.Random.Internal (StdGen(..))
import System.Random.SplitMix (mkSMGen, unseedSMGen)

import ExchangeAlgebra.Simulation.Types.Foundation (AgentIx(..), TermIx(..))

------------------------------------------------------------------
-- * Names and seeds
------------------------------------------------------------------

-- | Label of a named draw, of a namespace of setup streams, or of an observed row. Its encoding
-- is fixed ('labelWords'), unlike an arbitrary t'Data.Hashable.Hashable' value, whose hash may be
-- constant.
type Label = Text

-- | Structural seed of a model's input (random coefficients, networks). Distinct from
-- @runSeed@, the evaluator's seed of the stage coordinates; a driver records both.
type Seed = Int

-- | Number of one stream within a namespace (a column, a sector).
type Stream = Int

------------------------------------------------------------------
-- * The derivation
------------------------------------------------------------------

-- | A 64-bit key from which one generator is seeded ('seededGenerator').
type DerivationKey = Word64

-- | The odd constant @floor (2^64 / phi)@ added at every absorption.
golden :: Word64
golden = 0x9e37_79b9_7f4a_7c15

-- | The finalizer of SplitMix64 (Steele, Lea, and Flood 2014; Stafford's variant 13): a bijection
-- of 'Word64'.
mix64 :: Word64 -> Word64
mix64 z0 = z2 `xor` (z2 `shiftR` 31)
  where
    -- First xor-shift-multiply round.
    z1 :: Word64
    z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58_476d_1ce4_e5b9

    -- Second xor-shift-multiply round.
    z2 :: Word64
    z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d0_49bb_1331_11eb

-- | Absorbs one word into the running key. For a fixed key it is a bijection of the word.
absorb :: Word64 -> Word64 -> Word64
absorb key word = mix64 ((key `xor` word) + golden)

-- | The key of a list of words: absorbs them in order, starting from 0.
digest :: [Word64] -> Word64
digest = foldl' absorb 0

-- | An integer coordinate as a word: the integer modulo @2^64@ (two's complement), the same on
-- every word size for every value the machine's 'Int' represents.
intWord :: Int -> Word64
intWord = fromIntegral

------------------------------------------------------------------
-- * Label encoding
------------------------------------------------------------------

-- | The words of a label: its byte length counted in 'Word64', then its bytes in UTF-8
-- packed eight to a word, little endian, the last word padded with zero bytes.
-- Standard UTF-8 is total and injective on 'Text'.
--
-- Law (subject 'labelWords'; preconditions: finite labels whose byte length is below @2^64@;
-- relation: @labelWords a == labelWords b@ only if @a == b@ (injective), and no list is a proper
-- prefix of another; observation: the list; exact).
labelWords :: Label -> [Word64]
labelWords label = byteCount : pack bytes
  where
    bytes :: [Word8]
    bytes = ByteString.unpack (Text.encodeUtf8 label)

    -- The number of bytes, counted in Word64.
    byteCount :: Word64
    byteCount = foldl' (\count _ -> count + 1) 0 bytes

    -- Eight bytes to a word, little endian.
    pack :: [Word8] -> [Word64]
    pack []   = []
    pack rest = foldr (\b acc -> (acc `shiftL` 8) .|. fromIntegral b) 0 (take 8 rest)
              : pack (drop 8 rest)

-- | Domain of the evaluator's coordinates.
coordinateDomain :: Word64
coordinateDomain = 1

-- | Domain of the input boundary's streams.
setupDomain :: Word64
setupDomain = 2

-- | Domain of a named draw.
labelDomain :: Word64
labelDomain = 3

-- | Key of one evaluator coordinate: the run seed, the run-relative term index, the slot number
-- ('ExchangeAlgebra.Simulation.Types.slotIndex'), and the agent index, absorbed in that order after
-- the coordinate domain. A deterministic function of the four integers; the evaluator's generators
-- are @'seededGenerator' . 'coordinateKey'@.
--
-- The test suite checks exact reference keys, including @3786468572763441381@ for the
-- all-zero coordinate. Keys are distinct in the tested domain: seeds 0 to 3, term and agent
-- indices 0 to 31, and slot numbers 0 to 63.
coordinateKey :: Int
              -> TermIx
              -> Int
              -> AgentIx
              -> DerivationKey
coordinateKey seed (TermIx term) slot (AgentIx agent) =
  digest [coordinateDomain, intWord seed, intWord term, intWord slot, intWord agent]

-- | The generator a key seeds: @StdGen (mkSMGen key)@.
seededGenerator :: DerivationKey -> StdGen
seededGenerator = StdGen . mkSMGen

-- | The generator of a named draw: absorbs both words of the given generator's state, then the
-- label's words, after the label domain. Given the generator of a coordinate (whose state is a
-- function of the coordinate), the result is a deterministic function of the coordinate and the
-- label: the same label gives the same generator. Different labels give different inputs to the
-- digest. For the coordinate with seed 1729, term 0, slot 5, and agent 0, the test suite checks
-- that lowercase ASCII labels of length 0 to 3 produce distinct generator states. The
-- derivation assumes stream independence. It leaves the given generator unchanged.
labelledGenerator :: StdGen -> Label -> StdGen
labelledGenerator (StdGen state) label =
  seededGenerator (digest ([labelDomain, seedWord, gammaWord] ++ labelWords label))
  where
    -- The two words of the coordinate generator's state.
    seedWord, gammaWord :: Word64
    (seedWord, gammaWord) = unseedSMGen state

------------------------------------------------------------------
-- * Generators of the input boundary
------------------------------------------------------------------

-- | The generator of one stream of the input boundary, a deterministic function of the
-- structural seed, the stream number, and the namespace label, absorbed after the setup domain
-- (which separates its input from an evaluator coordinate of the same integers; the keys are not
-- guaranteed disjoint). A model's @setup@ draws random coefficients or networks from it; calling
-- it changes no other stream.
setupGenerator :: Seed -> Label -> Stream -> StdGen
setupGenerator seed label stream =
  seededGenerator (digest ([setupDomain, intWord seed, intWord stream] ++ labelWords label))
