{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}

-- | Four-term observation and timing copy of examples/basic/fixedPriceIO.hs.
module FixedPriceIO (main) where

-- ライブラリ内 module
import           ExchangeAlgebra.Journal
import qualified ExchangeAlgebra.Algebra  as EA
import           ExchangeAlgebra.Accounting.Account
import           ExchangeAlgebra.Accounting.Exchange
import qualified ExchangeAlgebra.Journal  as EJ
import qualified ExchangeAlgebra.Accounting.Closing as Closing
import qualified ExchangeAlgebra.Accounting.Transfer as Transfer
import ExchangeAlgebra.Accounting.Transfer ((.->), (|%), TransferShare(Relabel))
import           ExchangeAlgebra.Algebra.Value    (MoneyDecimal)  -- exact accounting value type

import           ExchangeAlgebra.Simulate

-- 外部ライブラリ
import qualified Data.HashMap.Strict     as HM
import qualified Data.Map.Strict         as M
import qualified Data.List               as L
import qualified Control.Monad           as CM
import           Control.DeepSeq (force, rnf)
import           Control.Exception (evaluate)
import           Control.Monad
import           Control.Monad.State
import           Control.Monad.ST
import           Data.Array.ST
import           Data.STRef
import           System.Random
import qualified Observe

import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getAllocationCounter)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)


------------------------------------------------------------------
-- * 時間構造の定義
------------------------------------------------------------------
type Term = Int

instance StateTime Term where
    initTerm = 1
    lastTerm = 4
    nextTerm = \x -> x + 1
    prevTerm = \x -> x - 1

------------------------------------------------------------------
-- ** 初期化用のパラメータ定義
------------------------------------------------------------------

data InitVar = InitVar {_initStock         :: Double -- 初期保有量
                       ,_steadyProduction  :: Double -- 定常的な生産
                       ,_inhouseRatio      :: Double -- 粗付加価値率
                       } deriving (Eq, Show)

instance InitVariables InitVar where


------------------------------------------------------------------
-- * イベントの定義
------------------------------------------------------------------

data EventName = SalesPurchase
               | Production
               | Plank
               deriving (Ord, Show, Enum, Eq, Bounded, Generic)

instance Hashable EventName where

instance Note EventName where
    plank = Plank

-- Event にするための宣言
instance Event EventName where


------------------------------------------------------------------
-- * 状態系の定義
------------------------------------------------------------------

------------------------------------------------------------------
-- ** 定常的な生産
------------------------------------------------------------------
type StedyProd = Double

-- |STRef として定義
newtype SP s = SP (STRef s StedyProd)

-- | UpdatableSTRef としてインスタンス宣言
instance UpdatableSTRef SP s StedyProd where
   _unwrapURef (SP x) = x
   _wrapURef x = (SP x)

-- | Updatable としてインスタンス宣言
instance Updatable Term InitVar SP s where
    type Inner SP s = STRef s StedyProd
    unwrap = _unwrapURef
    initialize _ _ e = newURef (_steadyProduction e)
    updatePattern _ = return DoNothing


------------------------------------------------------------------
-- ** 交換代数の定義
------------------------------------------------------------------

-- | 取引主体ID
type Company = Int

fstC = 1
lastC = 6

-- | 主体の集合
companies = [fstC .. lastC]

-- 交換代数元にするための宣言
instance Element Company where
    wildcard = -1
instance BaseClass Company where

type HatBase2 = HatBase ( AccountTitles
                         , Company      -- 財を区別するためのID
                         , Company      -- 経済主体ID
                         , CountUnit) -- 単位系

instance ExBaseClass HatBase2 where
    getAccountTitle (h :< (a,c,e,u))   = a
    setAccountTitle (h :< (a,c,e,u)) b = h :< (b,c,e,u)


-- | 取引
-- Accounting value type is MoneyDecimal (exact, construction-order-independent).
-- ABM params / coefficients / random draws stay Double and convert (realToFrac)
-- at the boundary where they enter the ledger; reported stock/profit convert back.
type Transaction = EJ.Journal (EventName,Term) MoneyDecimal HatBase2

compressPreviousTerm :: Term -> Transaction -> Transaction
compressPreviousTerm t le =
    EJ.fromMap $
        L.foldl'
            (\acc ev -> HM.adjust compress (ev, t) acc)
            (EJ.toMap le)
            [fstEvent .. lastEvent]

-- | 元帳
newtype Ledger s = Ledger (STRef s Transaction)

instance UpdatableSTRef Ledger s Transaction where
   _unwrapURef (Ledger x) = x
   _wrapURef x = (Ledger x)

-- | 自産業の生産財を100単位保持
initLedger :: Double -> ST s (Ledger s)
initLedger d = newURef
             $ EJ.fromList
             [ realToFrac d .@ Not :<(Products,e,e,Amount) .| (plank,initTerm)
             | e <- companies]

-- 一般化の適用
instance Updatable Term InitVar Ledger s where
    type Inner Ledger s = STRef s Transaction
    unwrap = _unwrapURef

    initialize _ _ e = initLedger (_initStock e)

    updatePattern _  = return Modify

    -- 過去のTermを次の期のTermに変更して追加する
    modify g t e x = do
        le <- readURef x
        let previous = EJ.toAlg $ termJournal (t - 1) le
        -- Invariant: the model ledger contains finite, nonnegative posting values.
        closing <- either (error . show) pure $ Closing.closingEntries previous
        let added = EA.bar (previous .+ closing) .| (plank, t)
            next = compressPreviousTerm (t - 1) (le .+ added)
        writeURef x next



------------------------------------------------------------------
-- ** 投入係数の定義
------------------------------------------------------------------

-- 投入係数行列
type InputCoefficient = Double

type Col = Company
type Row = Company
-- | (Commodity1, Commodity2) の配列
newtype ICTable s = ICTable (STArray s (Row, Col) InputCoefficient)

instance UpdatableSTArray ICTable s (Row, Col) InputCoefficient where
  _unwrapUArray (ICTable arr) = arr
  _wrapUArray arr = ICTable arr

-- | 乱数リストを生成 (0 ~ 1.0 の範囲)
generateRandomList :: StdGen -> Prelude.Int -> ([Double], StdGen)
generateRandomList g n = let (xs, g') = runState (replicateM n (state $ randomR (0, 1.0)))
                                                 (updateGen g 1000)
                       in let ys = L.map (\x -> if x < 0.1 then 0 else x) xs
                       in (ys, g')

-- ** 1つの Term に対する投入係数を生成 (乱数を使用, 列和 = 1)
initTermCoefficients :: StdGen -> Double -> M.Map Company [InputCoefficient]
initTermCoefficients g inhouseRatio =
    let generateRow g =
            let (vals, g') = generateRandomList g lastC
                total = sum vals
                normalized = L.map (\x -> (x / total)*inhouseRatio) vals -- 祖付加価値分差し引き
            in (normalized, g')
        (rows, _) = foldl (\(m, g0) c2 -> let (row, g1) = generateRow g0 in (M.insert c2 row m, g1)) (M.empty, g) companies
    in rows


-- ** 生産関数の初期状態 (STArray を使用, Term ごとに固定)
initICTables :: StdGen -> Double -> ST s (ICTable s)
initICTables g inhouseRatio = do
    arr <- newUArray ((fstC, fstC), (lastC, lastC)) 0  -- 初期値は0
    let termCoefficients = initTermCoefficients g inhouseRatio
    forM_ companies $ \c2 -> do
        let row = termCoefficients M.! c2  -- Term ごとに固定
        forM_ (zip companies row) $ \(c1, coef) ->
            writeUArray arr (c1, c2) coef
    return arr

-- | 生産関数の更新
-- 前の期の簿記から計算する
-- ただし,今回は価格固定なので変化なし
instance Updatable Term InitVar ICTable s where
    type Inner ICTable s = STArray s (Row, Col) InputCoefficient
    unwrap (ICTable a) = a
    initialize g _ e = initICTables g (_inhouseRatio e)
    updatePattern _ = return DoNothing

------------------------------------------------------------------
-- * World の定義
------------------------------------------------------------------
-- | 状態空間の定義
data World s = World { _ledger  :: Ledger s -- ^ 元帳
                     , _ics     :: ICTable s  -- ^ 投入係数
                     , _sp      :: SP s -- ^ 定常的な生産量
                     }
                     deriving (Generic)

------------------------------------------------------------------
-- * 汎用関数の定義
------------------------------------------------------------------
-- | 一単位の財の簿記を取得する
getOneProduction :: World s -> Term -> Company -> ST s Transaction
getOneProduction wld t c = do
    let arr =  (_ics wld)  -- ICTable を取得
    inputs <- CM.forM companies $ \c2 -> do
        -- c を生産するために必要な c2 の投入係数
        coef <- readUArray arr (c2, c)
        -- c2 の消費を記録（係数 0 は明示的に Zero へ正規化し、0:@base のゼロ投稿を作らない）
        return $ if coef == 0
                    then EJ.Zero
                    else realToFrac coef .@ Hat :<(Products, c2, c, Amount) .| (Production,t)
        -- すべての中間投入を結合
    let totalInput = EJ.fromList inputs
        -- 生産と投入の合計
        result = (1 .@ Not :<(Products, c, c, Amount) .| (Production,t)) .+ totalInput
    return result


-- | 一期の製品在庫保有量を取得する
getTermStock :: World s -> Term -> Company ->  ST s Double
getTermStock wld t e = do
    le <- readURef (_ledger wld)
    let tj = (.-) $ termJournal t le
        plusStock = norm $ EJ.projWithBase [Not:<(Products,e,e,Amount)] tj
        minusStock = norm $ EJ.projWithBase [Hat:<(Products,e,e,Amount)] tj

    return $ realToFrac (plusStock - minusStock)  -- exact MoneyDecimal -> Double for reporting

grossProfitRules :: Transfer.TransferTable HatBase2
grossProfitRules = either (error . show) id $ Transfer.mkTransferTable
    [ (Sales, (.#), (.#), (.#))           .-> (GrossProfit, (.#), (.#), (.#)) |% Relabel
    , (Purchases, (.#), (.#), (.#))       .-> (GrossProfit, (.#), (.#), (.#)) |% Relabel
    , (WageExpenditure, (.#), (.#), (.#)) .-> (GrossProfit, (.#), (.#), (.#)) |% Relabel
    , (Depreciation, (.#), (.#), (.#))    .-> (GrossProfit, (.#), (.#), (.#)) |% Relabel
    , (ValueAdded, (.#), (.#), (.#))      .-> (GrossProfit, (.#), (.#), (.#)) |% Relabel
    ]

-- | 一期の粗利益を取得する
getTermGrossProfit :: World s -> Term -> Company -> ST s Double
getTermGrossProfit wld t e = do
    le <- readURef (_ledger wld)
    let termTr = termJournal t le
        entries :: Transaction
        entries = either (error . show) id $ Transfer.transferEntriesBy id grossProfitRules termTr
        tr = termTr .+ entries
        plus  = norm $ EJ.projWithBase [Not:<(GrossProfit,(.#),e,Yen)] tr
        minus = norm $ EJ.projWithBase [Hat:<(GrossProfit,(.#),e,Yen)] tr
    return $ realToFrac (plus - minus)  -- exact MoneyDecimal -> Double for reporting

-- | 記帳
journal :: World s ->  Transaction -> ST s ()
journal wld Zero = return ()
journal wld js   = modifyURef (_ledger wld) (\x -> x .+ js)

-- | 指定した期のJorunalのみを抽出
termJournal :: Term -> Transaction -> Transaction
termJournal t = EJ.filterWithNote (\(e,t') _ -> t' == t )

-- | 投入係数の取得
-- 1単位の e1 の生産に必要な e2
getInputCoefficient :: World s -> Company -> Company -> ST s InputCoefficient
getInputCoefficient wld e1 e2 =  do
                let ics = (_ics wld)
                readUArray ics (e2,e1)


------------------------------------------------------------------
-- * イベントの定義
------------------------------------------------------------------

-- | イベントのインスタンス宣言
-- deriving Generic をしていれば
-- 空のインスタンス宣言で自動でinitSS,updateSSが使えるようになる
instance StateSpace Term InitVar EventName World s where
    event = event'

short :: Company -> Company -> Term -> Transaction -> MoneyDecimal
short i j t le
    = norm $ EJ.projWithBase [Hat:<(Products,j, i,Amount)]
           $ (.-)
           $ termJournal t le

buildShortageMap :: Term -> Transaction -> M.Map (Company, Company) MoneyDecimal
buildShortageMap t le =
    let termAlg = EJ.toAlg $ (.-) $ termJournal t le
    in L.foldl' go M.empty (EA.toList termAlg)
  where
    go acc (v :@ (Hat :< (Products, j, i, Amount))) = M.insertWith (+) (i, j) v acc
    go acc _                                         = acc

purchases :: Term -> World s -> ST s Transaction
purchases t wld = do
    le <- readURef (_ledger wld)
    let shortageMap = buildShortageMap t le
        o i j = M.findWithDefault 0 (i, j) shortageMap
    return $ sigma companies $ \i
           -> sigma (companies L.\\ [i]) $ \j
           -> ( (o i j) .@ Not :<(Products, j, i, Amount) -- 発注側 購入財
           .+ (o i j) .@ Hat :<(Cash,(.#),i,Yen)        -- 発注側 購入額
           .+ (o i j) .@ Not :<(Purchases,(.#),i,Yen)   -- 発注額 仕入高
           .+ (o i j) .@ Not :<(Cash,(.#),j,Yen)        -- 受注側 販売額
           .+ (o i j) .@ Not :<(Sales,(.#),j,Yen)       -- 受注側 売上高
           .+ (o i j) .@ Hat :<(Products, j, j,Amount) ) -- 受注側 販売材
           .| (SalesPurchase,t)

event' :: World s -> Term -> EventName -> ST s ()

------------------------------------------------------------------
-- 不足分を販売・購入する
event' wld t SalesPurchase = do
    toAdd <- purchases t wld
    journal wld toAdd

------------------------------------------------------------------
-- | 定常的な生産分を生産する
-- 投入制約なし (原材料がなくても生産可能)
event' wld t Production = do
    le <- readURef (_ledger wld)
    -- 定常的な生産量
    sp <- readURef (_sp wld)
    forM_ companies $ \e1 -> do
        op <- getOneProduction wld t e1  -- 1単位の生産簿記を取得
        journal wld (realToFrac sp .* op)  -- 生産処理を記帳

------------------------------------------------------------------
event' wld t Plank = return ()

------------------------------------------------------------------
-- * 実行
------------------------------------------------------------------

-- | Observe each term after its events and before the next term compresses it.
observeTerm :: String -> World RealWorld -> Term -> IO ()
observeTerm scenario world term = do
    journalAtTerm <- stToIO (termJournal term <$> readURef (_ledger world))
    stocks <- stToIO (mapM (getTermStock world term) companies)
    profits <- stToIO (mapM (getTermGrossProfit world term) companies)
    transfer <- either (die . show) pure $
        Transfer.transferEntriesBy id grossProfitRules journalAtTerm
    let algebra = EJ.toAlg journalAtTerm
        location = "fixed/" ++ scenario ++ "/" ++ show term
    closing <- either (die . show) pure (Closing.closingEntries algebra)
    Observe.observeJournal (location ++ "/ledger") journalAtTerm
    Observe.observeJournal (location ++ "/transfer") transfer
    Observe.observeAlg (location ++ "/closing") closing
    Observe.observeAlg (location ++ "/carry") (EA.bar (algebra .+ closing))
    Observe.observeValue location "query" (zip3 companies stocks profits)

data Mode = Observe | Time | Digest

-- | Read all companies' stock and profit results for a term.
readTerm :: World RealWorld -> Term -> IO [(Double, Double)]
readTerm world term = do
    stocks <- stToIO (mapM (getTermStock world term) companies)
    profits <- stToIO (mapM (getTermGrossProfit world term) companies)
    evaluate (force (zip stocks profits))

-- | Force the journal through the public posting fold after the model events.
forceJournal :: Transaction -> ()
forceJournal = HM.foldl' touchAlg () . EJ.toMap
  where
    touchAlg :: () -> EA.Alg MoneyDecimal HatBase2 -> ()
    touchAlg = EA.foldEntries touchPosting

    touchPosting :: () -> MoneyDecimal -> HatBase2 -> ()
    touchPosting () value (side :< (account, owner, company, unit)) =
        rnf value `seq` side `seq` account `seq` owner `seq` company `seq` unit `seq` ()

timeStage :: String -> Term -> String -> IO a -> IO a
timeStage scenario term stage action = do
    start <- getMonotonicTimeNSec
    before <- getAllocationCounter
    result <- action
    after <- getAllocationCounter
    end <- getMonotonicTimeNSec
    printf "fixed_time %s %d %s %d %d\n" scenario term stage (end - start) (before - after)
    pure result

digestTerm :: String -> Term -> Transaction -> IO ()
digestTerm scenario term journalAtTerm =
    printf "fixed_digest %s %d %d %s %s\n"
        scenario term postings (show (EA.norm journalAtTerm)) (Observe.digestLedger journalAtTerm)
  where
    postings :: Int
    postings = HM.foldl' (EA.foldEntries (\count _ _ -> count + 1)) 0 (EJ.toMap journalAtTerm)

runTerm :: Mode -> StdGen -> String -> InitVar -> World RealWorld -> Term -> IO ()
runTerm mode gen scenario env world term = case mode of
    Observe -> update >> observeTerm scenario world term
    Time -> do
        timeStage scenario term "build" build
        _ <- timeStage scenario term "read" (readTerm world term)
        pure ()
    Digest -> do
        build
        _ <- readTerm world term
        journalAtTerm <- stToIO (termJournal term <$> readURef (_ledger world))
        digestTerm scenario term journalAtTerm
  where
    update :: IO ()
    update = stToIO $ do
        updateAll gen term env world
        eventAll world term

    build :: IO ()
    build = do
        update
        ledger <- stToIO (readURef (_ledger world))
        evaluate (forceJournal ledger)

main :: IO ()
main = do
    arguments <- getArgs
    mode <- case arguments of
        []           -> pure Observe
        ["--observe"] -> pure Observe
        ["--time"]    -> pure Time
        ["--digest"]  -> pure Digest
        _             -> die "Usage: FixedPriceIO [--observe|--time|--digest]"
    let gen = mkStdGen 2025
        defaultEnv = InitVar {_initStock        = 20
                             ,_inhouseRatio     = 0.4
                             ,_steadyProduction = 10}
        plusEnv = defaultEnv {_steadyProduction = 12}
    forM_ [("default-prod", defaultEnv), ("plus-prod", plusEnv)] $ \(scenario, env) -> do
        world <- stToIO (initAll gen initTerm env)
        forM_ [initTerm .. lastTerm] (runTerm mode gen scenario env world)
