-- | The standard transactions of a fixed-price input-output economy, written as entries: a sale
-- between sectors, an import from the outside supplier, final consumption, and the opening
-- entries of stock, cash, and capital (Definitions 6.9.1--6.9.3, 6.13.3, and 6.14.4).
--
-- Each function returns 'Entries' and decides no quantity: the model passes the quantity, the
-- price, and the unit value it resolved, and posts the entries in its stage or opening action
-- ('ExchangeAlgebra.Simulation.Context.post', or
-- 'ExchangeAlgebra.Simulation.Context.entriesPosting' where the model assembles a posting itself).
-- Posting checks the entries in the order they are written here, so the first entry outside the
-- numeric domain decides the failure. A zero value adds no entry. Every opening entry pair balances
-- at value: the holding on one side, the owner's contribution on the other.
--
-- A t'Trade' identifies both parties, the good, and the purpose. Its checked roles choose the
-- customer's receiving account. A model classifies the route at setup
-- ('ExchangeAlgebra.Simulation.Template.Trade.Roles.classifyRoute') or reads it from a checked
-- cohort. The model also supplies its own entries for self supply.
--
-- Layer: template (fixed-price input-output). It uses the core's entries, the
-- axes, the contract purpose, and the receiving account of
-- "ExchangeAlgebra.Simulation.Template.Trade.Roles"; model stages and setups use it.
--
-- Reading order: t'Trade', 'sale', 'importDelivery', 'consumption', then the opening entries.
module ExchangeAlgebra.Simulation.Template.FixedPrice.Transaction
  ( -- * Trades between sectors
    Trade(..)
  , sale
  , importDelivery
    -- * Final consumption
  , consumption
    -- * Opening entries
  , openingStock
  , openingMaterials
  , openingCash
  , openingCapital
  ) where

import ExchangeAlgebra.Algebra.Base (CountUnit(..), HatBase)
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))

import ExchangeAlgebra.Simulation.Context ( Entries
                        , Side(..)
                        , Sided(..)
                        , (.@)
                        , (.+) )

import ExchangeAlgebra.Simulation.Template.Trade.Roles (Roles, receivingAccount)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good
                                , Price
                                , PurposeAxis
                                , Quantity )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys ( AccountAxes
                                , Party
                                , at
                                , money
                                , partySector )

------------------------------------------------------------------
-- * Trades between sectors
------------------------------------------------------------------

-- | What a sale and an import share: the checked roles, the route, and the unit price. The route
-- names both parties and is not checked here; the caller passes a route the roles accept
-- (see the module header). The purpose and the customer's role choose the receiving account
-- ('ExchangeAlgebra.Simulation.Template.Trade.Roles.receivingAccount').
data Trade a p = Trade
  { tradeRoles    :: !Roles     -- ^ The checked roles, for the customer's receiving account.
  , tradeSupplier :: !(Party a) -- ^ s: a producer, or the outside supplier w for an import.
  , tradeCustomer :: !(Party a) -- ^ c: a producer or a final-demand sector.
  , tradeGood     :: !Good      -- ^ g: the good delivered.
  , tradePurpose  :: !p         -- ^ The use of the delivery (material or capital).
  , tradePrice    :: !Price     -- ^ p: the unit price paid.
  }

-- | One domestic sale of @x@ units of the trade's good @g@ by supplier @s@ to customer @c@ at
-- price @p@, the supplier's products leaving at its unit cost @kappa@ (Definitions 6.9.1 and
-- 6.9.8):
--
-- > x ^<Products, g, s, Amount>  + x <B_c, g, c, Amount>
-- >   + x p <Cash, #, s, Dollar>   + x p ^<Cash, #, c, Dollar>
-- >   + x p <Sales, g, s, Dollar>  + x kappa <SalesCost, g, s, Dollar>
--
-- @B_c@ is the receiving account of the trade's purpose and customer: 'Machinery' for capital,
-- 'RawMaterials' for a producer, 'Products' for a final-demand sector. The entries are in this
-- order. A zero cost leaves out the SalesCost entry and a zero quantity leaves no entry; a
-- negative or non-finite value fails the post. Premise of the caller, not checked: the route is
-- domestic supply to another sector (@s /= c@).
sale :: (AccountAxes a, PurposeAxis p) => Trade a p -> Price -> Quantity -> Entries (HatBase a)
sale trade cost quantity = quantity    .@ Hat :< at supplier Products good Amount
                        .+ quantity    .@ Not :< at customer receiving good Amount
                        .+ payment     .@ Not :< money Cash supplier
                        .+ payment     .@ Hat :< money Cash customer
                        .+ payment     .@ Not :< at supplier Sales good Dollar
                        .+ valueAtCost .@ Not :< at supplier SalesCost good Dollar
  where
    roles    = tradeRoles trade
    supplier = tradeSupplier trade
    customer = tradeCustomer trade
    good     = tradeGood trade
    purpose  = tradePurpose trade
    price    = tradePrice trade

    -- The customer role and purpose select the receiving account.
    receiving :: AccountTitles
    receiving = receivingAccount roles purpose (partySector customer)

    -- x p: one Double multiplication for the monetary receipt, payment, and revenue.
    payment :: Price
    payment = quantity * price

    -- x kappa: the supplier's material cost of the goods sold.
    valueAtCost :: Price
    valueAtCost = quantity * cost

-- | One import of @x@ units of the trade's good @g@ by the outside supplier @w@ to producer @i@
-- at price @p@ (Definition 6.14.4); @w@ books no income:
--
-- > x ^<Products, g, w, Amount> + x p <Cash, #, w, Dollar>
-- >   + x <B_i, g, i, Amount>     + x p ^<Cash, #, i, Dollar>
--
-- @B_i@ is the receiving account of the trade's purpose and customer ('RawMaterials' for a
-- material import). The entries are in this order; values follow 'sale'. Premise of the caller,
-- not checked: the route is imported supply (the supplier is w, the good is imported, the
-- customer a producer).
importDelivery :: (AccountAxes a, PurposeAxis p) => Trade a p -> Quantity -> Entries (HatBase a)
importDelivery trade quantity = quantity .@ Hat :< at supplier Products good Amount
                             .+ payment  .@ Not :< money Cash supplier
                             .+ quantity .@ Not :< at customer receiving good Amount
                             .+ payment  .@ Hat :< money Cash customer
  where
    roles    = tradeRoles trade
    supplier = tradeSupplier trade
    customer = tradeCustomer trade
    good     = tradeGood trade
    purpose  = tradePurpose trade
    price    = tradePrice trade

    -- The customer role and purpose select the receiving account.
    receiving :: AccountTitles
    receiving = receivingAccount roles purpose (partySector customer)

    -- x p: the outside supplier's receipt and the customer's payment.
    payment :: Price
    payment = quantity * price

------------------------------------------------------------------
-- * Final consumption
------------------------------------------------------------------

-- | Final consumption of @x@ units of good @g@ by final-demand sector @f@, valued at price @p@
-- (Definition 6.9.2):
--
-- > x ^<Products, g, f, Amount> + x p <ConsumptionExpenditure, g, f, Dollar>
--
-- The quantity is the model's; a model that consumes what the sector received in a term reads it
-- with 'ExchangeAlgebra.Simulation.Template.FixedPrice.Readout.receivedOf'. Values follow 'sale'.
consumption :: AccountAxes a
            => Party a
            -> Good
            -> Price
            -> Quantity
            -> Entries (HatBase a)
consumption party good price x = x       .@ Hat :< at party Products good Amount
                               .+ payment .@ Not :< at party ConsumptionExpenditure good Dollar
  where
    -- x p: the value consumed by the final user.
    payment :: Price
    payment = x * price

------------------------------------------------------------------
-- * Opening entries
------------------------------------------------------------------

-- | Opening stock of the producer's own good, balanced by the owner's contribution in kind valued
-- at @v@ per unit (Definition 6.9.3; a model on the template values it at the unit material cost,
-- 'ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation.unitCost'):
--
-- > s <Products, g_i, i, Amount> + s v <CapitalStock, g_i, i, Dollar>
--
-- A zero value leaves out its entry (a producer without inputs has @v = 0@).
openingStock :: AccountAxes a
             => Party a
             -> Good
             -> Price
             -> Quantity
             -> Entries (HatBase a)
openingStock party good value quantity = quantity .@ Not :< at party Products good Amount
                                      .+ capital  .@ Not :< at party CapitalStock good Dollar
  where
    -- s v: the owner's contribution in kind at the supplied unit value.
    capital :: Price
    capital = quantity * value

-- | Opening stock of input good @g@ held as material by sector @i@, balanced by the owner's
-- contribution valued at the good's purchase price @p_g@ (Definition 6.15.9):
--
-- > r <RawMaterials, g, i, Amount> + r p_g <CapitalStock, g, i, Dollar>
--
-- The model passes only a positive quantity @r@; an imported good uses its own price.
openingMaterials :: AccountAxes a
                 => Party a
                 -> Good
                 -> Price
                 -> Quantity
                 -> Entries (HatBase a)
openingMaterials party good price quantity = quantity .@ Not :< at party RawMaterials good Amount
                                          .+ capital  .@ Not :< at party CapitalStock good Dollar
  where
    -- r p_g: the owner's contribution in kind at the material's purchase price.
    capital :: Price
    capital = quantity * price

-- | Opening cash of a sector, balanced by the owner's contribution of the same value
-- (Definition 6.9.3). Cash carries no good, so both entries hold the ledger value @#@ on the good
-- axis:
--
-- > m <Cash, #, i, Dollar> + m <CapitalStock, #, i, Dollar>
--
-- The model supplies the amount.
openingCash :: AccountAxes a => Party a -> Quantity -> Entries (HatBase a)
openingCash party quantity = quantity .@ Not :< money Cash party
                          .+ quantity .@ Not :< money CapitalStock party

-- | Opening machinery of capital good @g@ held by sector @i@, balanced by the owner's contribution
-- valued at the good's price @p@ (Definition 6.13.3):
--
-- > k <Machinery, g, i, Amount> + k p <CapitalStock, g, i, Dollar>
openingCapital :: AccountAxes a
               => Party a
               -> Good
               -> Price
               -> Quantity
               -> Entries (HatBase a)
openingCapital party good price quantity = quantity .@ Not :< at party Machinery good Amount
                                        .+ capital  .@ Not :< at party CapitalStock good Dollar
  where
    -- k p: the owner's contribution in machinery at its price.
    capital :: Price
    capital = quantity * price
