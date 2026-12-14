{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | The roles of the sectors of a fixed-price input-output economy and the classification of its
-- routes: the producers (from a validated product map), the final-demand sectors, and the outside
-- supplier with the imported goods it alone supplies (Definitions 6.8.1, 6.9, and 6.14.1).
-- 'mkRoles' checks the declaration once; the other inputs that name sectors and goods (the
-- coefficient table, the trade network, a route) are checked against the checked t'Roles', and a
-- route is classified as domestic, self, or imported supply.
--
-- Layer: template (fixed-price input-output). It uses the axes, the product map
-- of "ExchangeAlgebra.Simulation.Template.Vocabulary.Product", the coefficients of
-- "ExchangeAlgebra.Simulation.Template.InputOutput.Technology", the trade network of
-- "ExchangeAlgebra.Simulation.Template.InputOutput.Network", and the purpose of
-- "ExchangeAlgebra.Simulation.Template.Trade.Contract". A model checks its input at setup. A stage
-- reads t'Roles' among its parameters (supplier resolution, the receiving account). Final-demand
-- quantities and the opening contracts are not here: the model owns them.
--
-- A model declares each role once: the producers are the product map's sectors, the final-demand
-- sectors and the outside supplier come from the model's input. t'Roles' only holds what was
-- checked; its constructor is not exported.
--
-- Reading order: t'ForeignSupply', t'Roles' and 'RoleError', 'mkRoles', the queries, the checks of
-- the other inputs, then 'Supply', 'RouteError', 'classifyRoute', and 'receivingAccount'.
module ExchangeAlgebra.Simulation.Template.Trade.Roles
  ( -- * Declared roles
    ForeignSupply(..)
  , Roles
  , RoleError(..)
  , mkRoles
    -- * Role queries
  , finalSectorsOf
  , foreignSupplyOf
  , importedGoodsOf
  , goodSuppliers
    -- * Inputs checked against the roles
  , checkInputGoods
  , checkNetworkRoles
    -- * Route classification
  , Supply(..)
  , RouteError(..)
  , classifyRoute
  , receivingAccount
  ) where

import Control.Monad (unless, when)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import GHC.Generics (Generic)

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Simulation.Network (edges, nodes)

import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good
                                , PurposeAxis(isCapital)
                                , SectorId
                                , isNegativeGood
                                , isNegativeSector)
import ExchangeAlgebra.Simulation.Template.InputOutput.Network (TradeNetwork)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductMap
                                   , producedGoods
                                   , producersOf
                                   , productOf
                                   , productSectors)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology (Coefficients(..))

------------------------------------------------------------------
-- * Declared roles
------------------------------------------------------------------

-- | The outside supplier w and the imported goods G^m it alone supplies (Definition 6.14.1). w
-- produces nothing, holds no record, and is no agent; imports are not substitutes for domestic
-- goods even when they match one. The model's input form of the role: 'mkRoles' checks it.
data ForeignSupply = ForeignSupply
  { fsSupplier :: !SectorId   -- ^ w: neither a producer nor a final-demand sector.
  , fsGoods    :: !(Set Good) -- ^ G^m: disjoint from the domestic products.
  }
  deriving stock (Eq, Show, Generic)

-- | The checked roles of an economy (Definitions 6.8.1, 6.9, and 6.14.1): the producers and their
-- goods, the final-demand sectors, and the optional outside supplier with its goods. Built only by
-- 'mkRoles', so a value always satisfies: identifiers are nonnegative (none is an
-- ExchangeAlgebra wildcard),
-- no final-demand sector produces, the outside supplier is neither a producer nor a final-demand
-- sector, and no imported good is a domestic product. The final-demand set may be empty (a closed
-- model of producers only).
data Roles = Roles
  { rolesProducts :: !ProductMap            -- ^ Producers and their goods.
  , rolesFinal    :: !(Set SectorId)        -- ^ F: final-demand sectors.
  , rolesForeign  :: !(Maybe ForeignSupply) -- ^ w and G^m; 'Nothing' for a closed economy.
  }
  deriving stock (Eq, Show)

-- | Why the roles, or an input checked against them, were rejected. Every case is an input
-- rejection at the model's boundary (failure kind (a)).
data RoleError
  = NegativeRoleSector SectorId
    -- ^ A final-demand sector or the outside supplier has a negative identifier.
  | NegativeRoleGood Good
    -- ^ An imported good has a negative identifier.
  | FinalSectorProduces SectorId
    -- ^ The smallest final-demand sector that is also a producer.
  | ForeignSupplierConflict SectorId
    -- ^ The outside supplier is also a producer or a final-demand sector (Definition 6.14.1).
  | ImportGoodProduced Good
    -- ^ The smallest imported good that is also a domestic product (Definition 6.14.1).
  | UnproducedInputGoods (Set Good)
    -- ^ Goods with a positive coefficient that are neither produced nor imported.
  | ImportCustomerOutsideProducers (Good, SectorId)
    -- ^ The first coefficient key of an imported good, zero or not, whose customer is not a
    -- producer (Definition 6.14.1).
  | VertexOutsideRoles SectorId
    -- ^ A network vertex that is neither a producer, a final-demand sector, nor the outside
    -- supplier (Definition 6.8.1).
  | EdgeOutsideRoles SectorId SectorId
    -- ^ A network edge (supplier, customer) that breaks the roles of Definition 6.8.1.
  deriving stock (Eq, Show)

-- | Checks the declared roles against a validated product map, first failure wins (Definitions 6.9
-- and 6.14.1): the identifiers of the final-demand sectors in ascending order, of the outside
-- supplier, and of the imported goods in ascending order ('NegativeRoleSector',
-- 'NegativeRoleGood'); then a final-demand sector that produces ('FinalSectorProduces', the
-- smallest); then the outside supplier among the producers or the final-demand sectors
-- ('ForeignSupplierConflict'); then an imported good that is produced ('ImportGoodProduced', the
-- smallest). The producers are the product map's sectors: the model does not declare them again.
-- Pure; total.
mkRoles :: ProductMap -> Set SectorId -> Maybe ForeignSupply -> Either RoleError Roles
mkRoles products finals outside = do
  mapM_ (Left . NegativeRoleSector) $ Set.lookupMin $ Set.filter isNegativeSector finals
  mapM_ checkSupplierIdentifier outside
  mapM_ (Left . NegativeRoleGood) $ Set.lookupMin $ Set.filter isNegativeGood imported
  mapM_ (Left . FinalSectorProduces) $ Set.lookupMin $ Set.intersection finals producing
  mapM_ checkSupplierConflict outside
  mapM_ (Left . ImportGoodProduced)
    $ Set.lookupMin
    $ Set.intersection imported (producedGoods products)
  pure (Roles products finals outside)
  where
    producing :: Set SectorId
    producing = productSectors products

    -- G^m: empty for a closed declaration.
    imported :: Set Good
    imported = maybe Set.empty fsGoods outside

    -- The outside supplier's identifier follows all final-demand identifiers.
    checkSupplierIdentifier :: ForeignSupply -> Either RoleError ()
    checkSupplierIdentifier supplied =
      when (isNegativeSector (fsSupplier supplied))
        $ Left
        $ NegativeRoleSector (fsSupplier supplied)

    -- w cannot have either domestic role.
    checkSupplierConflict :: ForeignSupply -> Either RoleError ()
    checkSupplierConflict supplied =
      when (supplier `Set.member` producing || supplier `Set.member` finals)
        $ Left
        $ ForeignSupplierConflict supplier
      where supplier = fsSupplier supplied

------------------------------------------------------------------
-- * Role queries
------------------------------------------------------------------

-- | F: the final-demand sectors, possibly empty.
finalSectorsOf :: Roles -> Set SectorId
finalSectorsOf = rolesFinal

-- | The outside supplier w and G^m, or 'Nothing' for a closed economy.
foreignSupplyOf :: Roles -> Maybe ForeignSupply
foreignSupplyOf = rolesForeign

-- | G^m: the imported goods; empty for a closed economy.
importedGoodsOf :: Roles -> Set Good
importedGoodsOf = maybe Set.empty fsGoods . rolesForeign

-- | The suppliers of a good (Definition 6.14.1): the outside supplier alone for an imported good,
-- otherwise the good's domestic producers (empty for a good nobody supplies). The resolution a
-- model hands to 'ExchangeAlgebra.Simulation.Template.InputOutput.Network.mkNetworkWithSuppliers'.
-- Total.
goodSuppliers :: Roles -> Good -> Set SectorId
goodSuppliers roles good = case rolesForeign roles of
  Just outside | good `Set.member` fsGoods outside -> Set.singleton (fsSupplier outside)
  _                                                 -> producersOf (rolesProducts roles) good

------------------------------------------------------------------
-- * Inputs checked against the roles
------------------------------------------------------------------

-- | Checks the goods of a coefficient table against the roles, first failure wins (Definitions
-- 6.3.1 and 6.14.1): every good with a positive coefficient is produced or imported
-- ('UnproducedInputGoods', all such goods); then every key of an imported good, a zero one
-- included, names a producer as customer ('ImportCustomerOutsideProducers', the first key in
-- ascending order). Pure; total.
checkInputGoods :: Roles -> Coefficients -> Either RoleError ()
checkInputGoods roles (Coefficients table) = do
  unless (Set.null missing) (Left (UnproducedInputGoods missing))
  mapM_ (Left . ImportCustomerOutsideProducers) invalidCustomers
  where
    -- Positive input goods not supplied at home or abroad.
    missing :: Set Good
    missing = Set.difference positiveGoods availableGoods

    -- Zero coefficients do not require a source.
    positiveGoods :: Set Good
    positiveGoods = Set.map fst
                  $ Map.keysSet
                  $ Map.filter (> 0) table

    availableGoods :: Set Good
    availableGoods = producedGoods (rolesProducts roles) <> importedGoodsOf roles

    -- Import customer membership applies even to zero-valued keys, in ascending key order.
    invalidCustomers :: [(Good, SectorId)]
    invalidCustomers = [ key
                       | key@(good, customer) <- Map.keys table
                       , good `Set.member` importedGoodsOf roles
                       , customer `Set.notMember` productSectors (rolesProducts roles) ]

-- | Checks a trade network against the roles (Definition 6.8.1), first failure wins: every vertex
-- is a producer, a final-demand sector, or the outside supplier ('VertexOutsideRoles', the first
-- vertex in the network's order), isolated or not; then every edge (s, c) has s a producer or the
-- outside supplier, c a producer or a final-demand sector, and never the outside supplier selling
-- to a final-demand sector ('EdgeOutsideRoles', the first edge in the network's order). Pure;
-- total.
checkNetworkRoles :: Roles -> TradeNetwork SectorId -> Either RoleError ()
checkNetworkRoles roles network = do
  mapM_ checkVertex (nodes network)
  mapM_ checkEdge (edges network)
  where
    -- Domestic producers come only from the checked product map.
    isProducer :: SectorId -> Bool
    isProducer sector = sector `Set.member` productSectors (rolesProducts roles)

    isFinal :: SectorId -> Bool
    isFinal sector = sector `Set.member` rolesFinal roles

    isOutside :: SectorId -> Bool
    isOutside sector = Just sector == (fsSupplier <$> rolesForeign roles)

    -- Isolated vertices must also belong to the declared roles.
    checkVertex :: SectorId -> Either RoleError ()
    checkVertex sector =
      unless (isProducer sector || isFinal sector || isOutside sector)
        $ Left
        $ VertexOutsideRoles sector

    -- w supplies producers only; final users and w never supply domestic inputs.
    checkEdge :: (SectorId, SectorId) -> Either RoleError ()
    checkEdge (supplier, customer) =
      unless ((isProducer supplier || isOutside supplier)
              && (isProducer customer || isFinal customer)
              && not (isOutside supplier && isFinal customer))
        $ Left
        $ EdgeOutsideRoles supplier customer

------------------------------------------------------------------
-- * Route classification
------------------------------------------------------------------

-- | How a route's good reaches its customer (Definitions 6.8.1 and 6.14.1).
data Supply
  = DomesticSupply -- ^ A producer sells its own good to another producer or to final demand.
  | SelfSupply     -- ^ A producer supplies its own good to itself.
  | ImportedSupply -- ^ The outside supplier delivers an imported good to a producer.
  deriving stock (Eq, Ord, Show)

-- | Why a route does not fit the roles. The caller keeps the route (a contract key, or the
-- supplier, customer, and good) with the error.
data RouteError
  = SupplierOutsideRoles
    -- ^ The supplier is neither a producer nor the outside supplier.
  | GoodNotSupplied (Maybe Good)
    -- ^ The good is not the supplier's: the producer's own good for a domestic supplier, or
    -- 'Nothing' when the outside supplier's good is not imported.
  | CustomerOutsideRoles
    -- ^ A producer's customer is neither a producer nor a final-demand sector (the outside
    -- supplier included).
  | ImportCustomerNotProducer
    -- ^ The outside supplier's customer is not a producer (it never sells to final demand).
  deriving stock (Eq, Show)

-- | Classifies the route (supplier, customer, good), first failure wins (Definitions 6.8.1 and
-- 6.14.1). The outside supplier: the good is imported, then the customer is a producer
-- ('ImportedSupply'). A producer: the good is its own, then the customer is itself
-- ('SelfSupply'), another producer or a final-demand sector ('DomesticSupply'). Any other supplier
-- is 'SupplierOutsideRoles'. The purpose is not part of the classification; a model's own rules
-- on purpose or on self supply (an opening policy, say) come after it. Pure; total.
classifyRoute :: Roles
              -> SectorId
              -> SectorId
              -> Good
              -> Either RouteError Supply
classifyRoute roles supplier customer good
  | Just supplier == (fsSupplier <$> rolesForeign roles) = imported
  | supplier `Set.member` productSectors products        = domestic
  | otherwise                                           = Left SupplierOutsideRoles
  where
    products :: ProductMap
    products = rolesProducts roles

    -- Imported goods are checked before the producer-only customer rule.
    imported :: Either RouteError Supply
    imported
      | good `Set.notMember` importedGoodsOf roles       = Left (GoodNotSupplied Nothing)
      | customer `Set.notMember` productSectors products = Left ImportCustomerNotProducer
      | otherwise                                       = Right ImportedSupply

    -- Domestic supply checks the own good before any customer role.
    domestic :: Either RouteError Supply
    domestic
      | suppliedGood /= Just good = Left (GoodNotSupplied suppliedGood)
      | customer == supplier      = Right SelfSupply
      | isDomesticCustomer        = Right DomesticSupply
      | otherwise                 = Left CustomerOutsideRoles

    -- The supplier's checked own-good lookup can still be absent.
    suppliedGood :: Maybe Good
    suppliedGood = productOf products supplier

    -- A domestic customer is either another producer or a final user.
    isDomesticCustomer :: Bool
    isDomesticCustomer = customer `Set.member` productSectors products
                         || customer `Set.member` rolesFinal roles

-- | The account a delivery enters at the customer (Definition 6.9.1): 'Machinery' for capital use,
-- otherwise 'RawMaterials' for a producer and 'Products' for any other customer. Read at a stage
-- for a customer of a route 'classifyRoute' accepted at setup, which makes the other customer a
-- final-demand sector; total, so the stage does not check the route again.
receivingAccount :: PurposeAxis p => Roles -> p -> SectorId -> AccountTitles
receivingAccount roles purpose customer
  | isCapital purpose                                          = Machinery
  | customer `Set.member` productSectors (rolesProducts roles) = RawMaterials
  | otherwise                                                  = Products
