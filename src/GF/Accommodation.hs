{-|
Copyright   : (c) Koharu Saeki, 2026
Licence     : All right reserved
Maintainer  : Koharu Saeki
Stability   : experimental

Global accommodation: when the proof search for an underspecified term
fails, a constant of the Pi closure of its type is added to the signature.
-}

module GF.Accommodation (
  piClosure
  , underspecifiedTerms
  , constantName
  , isAccommodated
  , FailedSearch
  , firstOrFailures
  ) where

import Control.Monad (unless)             --base
import Control.Monad.IO.Class (liftIO)    --base
import Data.Char (isDigit)                --base
import Data.IORef (IORef, newIORef, readIORef, modifyIORef)  --base
import qualified Data.Text.Lazy as T      --text
import qualified ListT                    --list-t
import qualified DTS.UDTTdeBruijn as U    --lightblue
import qualified DTS.DTTdeBruijn as DTT   --lightblue
import qualified DTS.QueryTypes as QT     --lightblue

-- | The type @(x1:A1) -> ... -> (xn:An) -> A@ of a type @A@ in a context,
-- where @x1:A1, ..., xn:An@ are the entries of the context (newest first)
-- which @A@ depends on, directly or through another entry.
piClosure :: DTT.Context -> DTT.Preterm -> DTT.Preterm
piClosure ctx typ = foldl abstract typ ctx
  where
    abstract t entry
      | usesNewest t = DTT.Pi entry t
      | otherwise = DTT.shiftIndices t (-1) 0
    usesNewest t = DTT.subst t DTT.Bot 0 /= t

-- | How many underspecified terms a preterm has.
underspecifiedTerms :: U.Preterm -> Int
underspecifiedTerms term = case term of
  U.Asp m -> 1 + underspecifiedTerms m
  U.Pi a b -> sum $ map underspecifiedTerms [a, b]
  U.Lam m -> underspecifiedTerms m
  U.App m n -> sum $ map underspecifiedTerms [m, n]
  U.Not m -> underspecifiedTerms m
  U.Sigma a b -> sum $ map underspecifiedTerms [a, b]
  U.Pair m n -> sum $ map underspecifiedTerms [m, n]
  U.Proj _ m -> underspecifiedTerms m
  U.Disj a b -> sum $ map underspecifiedTerms [a, b]
  U.Iota _ m -> underspecifiedTerms m
  U.Unpack p l m n -> sum $ map underspecifiedTerms [p, l, m, n]
  U.Succ m -> underspecifiedTerms m
  U.Natrec p l m n -> sum $ map underspecifiedTerms [p, l, m, n]
  U.Eq a m n -> sum $ map underspecifiedTerms [a, m, n]
  U.Refl a m -> sum $ map underspecifiedTerms [a, m]
  U.Idpeel p l m -> sum $ map underspecifiedTerms [p, l, m]
  U.Lamvec m -> underspecifiedTerms m
  U.Appvec _ m -> underspecifiedTerms m
  U.Ann m _ -> underspecifiedTerms m
  _ -> 0

-- | The name of the n-th accommodated constant.
constantName :: Int -> DTT.ConName
constantName n = T.pack $ "acc" ++ show n

-- | Whether a name is @acc@ followed by a number, unlike e.g. @accountant@.
isAccommodated :: DTT.ConName -> Bool
isAccommodated name = case T.stripPrefix "acc" name of
  Just number -> not (T.null number) && T.all isDigit number
  Nothing -> False

-- | The context and the type of a proof search which found nothing.
type FailedSearch = (DTT.Context, DTT.Preterm)

-- | Runs a type check with the prover.  When it yields nothing, returns the
-- proof searches which failed during it, in order and without repetition.
firstOrFailures :: QT.Prover
                   -> (QT.Prover -> ListT.ListT IO a)
                   -> IO (Either [FailedSearch] (a, ListT.ListT IO a))
firstOrFailures prover check = do
  failures <- newIORef []
  first <- ListT.uncons $ check $ recording failures prover
  case first of
    Just result -> return $ Right result
    Nothing -> Left . reverse <$> readIORef failures

recording :: IORef [FailedSearch] -> QT.Prover -> QT.Prover
recording failures prover query@(DTT.ProofSearchQuery _ ctx typ) = do
  first <- liftIO $ ListT.uncons $ prover query
  case first of
    Just (diagram, more) -> ListT.cons diagram more
    Nothing -> do
      liftIO $ do
        seen <- readIORef failures
        unless ((ctx, typ) `elem` seen) $ modifyIORef failures ((ctx, typ) :)
      ListT.fromFoldable []
