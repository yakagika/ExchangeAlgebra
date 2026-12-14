{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

-- | Checked posting construction and opening-error location for any hatted base. This generic
-- layer uses ExchangeAlgebra posting validation and preserves evaluator error coordinates. Read
-- 'accountEntry' first, then 'initialAccountEntry' and its location helpers.
module ExchangeAlgebra.Simulation.Posting
  ( -- * Opening errors
    postedError
  , initialPosted
    -- * Checked entries
  , accountEntry
  , initialAccountEntry
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import ExchangeAlgebra.Algebra.Base (BasePart, HatBaseClass)
import ExchangeAlgebra.Algebra.Posting ( PostSide
                                       , PostedError
                                       , Posting
                                       , entry
                                       , posted)

import ExchangeAlgebra.Simulation.Eval (liftPosted)
import ExchangeAlgebra.Simulation.Types (EvalError(..), Located(..))

------------------------------------------------------------------
-- * Opening errors
------------------------------------------------------------------

-- | Preserves a checked posting cause with only the opening source filled.
postedError :: Text -> PostedError -> EvalError
postedError source = EvalPosted . Located Nothing
                                          Nothing
                                          Nothing
                                          (Just source)

-- | Attaches the opening source while leaving term, stage, and agent unset for the evaluator.
initialPosted :: Text -> Either PostedError a -> Either EvalError a
initialPosted source = either (Left . postedError source) Right

------------------------------------------------------------------
-- * Checked entries
------------------------------------------------------------------

-- | Checks an entry amount, preserving the ExchangeAlgebra posting error without execution
-- coordinates.
accountEntry :: HatBaseClass b
             => PostSide
             -> Double
             -> BasePart b
             -> Either EvalError (Posting Double b)
accountEntry side amount base = liftPosted (entry side <$> posted amount <*> pure base)

-- | Checks an opening entry and identifies its source and concrete base on failure.
initialAccountEntry :: (HatBaseClass b, Show (BasePart b))
                    => Text
                    -> PostSide
                    -> Double
                    -> BasePart b
                    -> Either EvalError (Posting Double b)
initialAccountEntry source side amount base =
  initialPosted (source <> ": " <> Text.pack (show base))
                (entry side <$> posted amount <*> pure base)

