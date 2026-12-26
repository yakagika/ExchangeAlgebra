{-# LANGUAGE ScopedTypeVariables #-}

{- |
    Module     : ExchangeAlgebra.Simulation.Groups

    Division of the agents of a stage into groups for parallel work, and its inverse. This module is
    not a public entry point.
-}
module ExchangeAlgebra.Simulation.Groups (roundRobin, fromRoundRobin) where

import Data.List (transpose)
import Control.Parallel (pseq)
import Data.Array (Array, listArray, (!))

-- | Assign the values of a list round-robin to this many groups: the first value to the first
-- group, the second to the second, and, after the last group, the next value to the first again. A
-- number below one counts as one. A number above the length of the list is lowered to it, because
-- the groups beyond it would be empty. An empty list gives one empty group.
-- Invariant: positions run from zero to the length minus one, the bounds of the table.
roundRobin :: forall value. Int -> [value] -> [[value]]
roundRobin count values = table `pseq`
    [ [table ! position | position <- [first, first + groups .. size - 1]]
    | first <- [0 .. groups - 1] ]
  where
    size :: Int
    size = length values

    groups :: Int
    groups = max 1 (min count size)

    -- Forced before the groups, so that sparks do not compete to build it.
    table :: Array Int value
    table = listArray (0, size - 1) values

-- | The inverse of 'roundRobin' for lists with one element per value: one element of each group in
-- turn. The longer groups come first, so the last round holds the values that remain.
fromRoundRobin :: [[a]] -> [a]
fromRoundRobin = concat . transpose
