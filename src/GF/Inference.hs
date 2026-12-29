{-|
Copyright   : (c) Koharu Saeki, 2026
Licence     : All right reserved
Maintainer  : Koharu Saeki
Stability   : experimental

Inference over the FraCaS GF treebank: translation, felicity checks of each
sentence, and proof search over the context they build.
-}

module GF.Inference (
  -- * Translation
  Sentence(..)
  , Translation(..)
  , translateProblem
  -- * Felicity checks
  , FelicityCheck(..)
  , Discourse(..)
  , Branch(..)
  , discourse
  -- * Inference
  , Verdict(..)
  , Result(..)
  , paths
  , verdictOf
  , inferAll
  , infer
  ) where

import Control.Monad.IO.Class (liftIO)    --base
import qualified ListT                    --list-t
import qualified PGF                      --gf
import qualified DTS.UDTTdeBruijn as U    --lightblue
import qualified DTS.DTTdeBruijn as DTT   --lightblue
import qualified DTS.QueryTypes as QT     --lightblue
import qualified DTS.TypeChecker as TY    --lightblue
import qualified Interface.Tree as Tree   --lightblue
import qualified GF.ToDTS as ToDTS        --lightblue
import qualified GF.TreebankLoader as TB  --lightblue
import qualified GF.Accommodation as Acc  --lightblue

-- | A sentence of a problem, with the representations the translation gives it.
data Sentence = Sentence {
  role :: String          -- ^ @Premise n@ or @Hypothesis@
  , tree :: PGF.Expr      -- ^ The abstract syntax tree of the treebank
  , preterm :: U.Preterm  -- ^ Its UDTT semantic representation
  }

-- | The translation of a whole problem.
data Translation = Translation {
  signature :: DTT.Signature  -- ^ The constants which the sentences introduce
  , sentences :: [Sentence]   -- ^ The premises, followed by the hypothesis
  }

-- | Translates the premises and the hypothesis of a problem (not the question).
translateProblem :: TB.Problem -> Either String Translation
translateProblem problem = do
  hypo <- maybe (Left "the problem has no hypothesis") Right $ TB.hypothesis problem
  let trees = TB.premises problem ++ [hypo]
      roles = [ "Premise " ++ show i
              | i <- [(1::Int) .. length (TB.premises problem)] ] ++ ["Hypothesis"]
  preterms <- mapM translate trees
  return Translation { signature = ToDTS.signatureOf trees
                     , sentences = zipWith3 Sentence roles trees preterms }
  where
    translate expr = case ToDTS.gfToDts expr of
                       Right preterm' -> Right preterm'
                       Left err -> Left $ show err ++ " in " ++ PGF.showExpr [] expr

-- | The semantic felicity check of one sentence.
data FelicityCheck = FelicityCheck {
  checkedRole :: String            -- ^ The role of the sentence checked
  , checkQuery :: U.TypeCheckQuery -- ^ The judgment built before the check
  , checkDiagram :: QT.DTTProofDiagram
  }

-- | The felicity checks of a discourse as a lazy tree, like
-- 'DTS.NaturalLanguageInference.ParseResult' without parse trees.  Each
-- result of a check is a branch whose context the rest of the discourse uses.
data Discourse =
  Next Sentence (ListT.ListT IO Branch)
  | Final DTT.ProofSearchQuery DTT.ProofSearchQuery  -- ^ Hypothesis, and its negation
  | NoSentence

-- | One result of the felicity check of a sentence.
data Branch = Branch {
  branchCheck :: FelicityCheck
  , branchAccommodated :: DTT.Signature  -- ^ Constants added for this result
  , branchRest :: Discourse
  }

-- | Checks each sentence in the context the previous ones built (newest
-- first), keeping up to n results per sentence (a negative n: all).  When a
-- check yields nothing, the Pi closure of the first failed proof search is
-- added to the signature as a constant and the check is run again, at most
-- once per underspecified term; the hypothesis included.
discourse :: QT.Prover
             -> Int   -- ^ How many type check results to keep per sentence
             -> Bool  -- ^ Whether to log the type checking
             -> DTT.Signature
             -> DTT.Context
             -> [Sentence]
             -> Discourse
discourse = discourseFrom 0

-- | 'discourse' after n constants have been accommodated.
discourseFrom :: Int -> QT.Prover -> Int -> Bool
                 -> DTT.Signature -> DTT.Context -> [Sentence] -> Discourse
discourseFrom _ _ _ _ sig ctx [] = case ctx of
  [] -> NoSentence
  (hypo:prems) -> Final (DTT.ProofSearchQuery sig prems hypo)
                        (DTT.ProofSearchQuery sig prems $ DTT.Pi hypo DTT.Bot)
discourseFrom n prover nTypeCheck verbose sig ctx (sentence:rest) =
  Next sentence $ do
    (added, sig', check) <- candidates (Acc.underspecifiedTerms $ preterm sentence) [] sig
    let ctx' = DTT.trm (Tree.node (checkDiagram check)) : ctx
    return $ Branch check added (discourseFrom (n + length added) prover nTypeCheck verbose sig' ctx' rest)
  where
    candidates :: Int -> DTT.Signature -> DTT.Signature
                  -> ListT.ListT IO (DTT.Signature, DTT.Signature, FelicityCheck)
    candidates budget added sig' = do
      outcome <- liftIO $ Acc.firstOrFailures prover $ checksIn sig'
      case outcome of
        Right (check, more) ->
          fmap (\c -> (reverse added, sig', c)) $ ListT.cons check more
        Left failures ->
          case [ typ | budget > 0, (c, a) <- failures
                     , let typ = Acc.piClosure c a, typ `notElem` map snd sig' ] of
            (typ:_) -> let constant = (Acc.constantName $ 1 + n + length added, typ)
                       in candidates (budget - 1) (constant : added) (constant : sig')
            [] -> ListT.fromFoldable []
    checksIn s p =
      let query = U.Judgment s ctx (preterm sentence) DTT.Type
      in fmap (FelicityCheck (role sentence) query)
              $ takeNbest nTypeCheck $ TY.typeCheck p verbose query

-- | The outcome of running a problem.
data Verdict =
  Infelicitous String  -- ^ The named sentence yielded no type check diagram.
  | Felicitous Result

-- | Every query and diagram of one path, so that a caller can show them.
data Result = Result {
  answer :: TB.Answer
  , contxt :: DTT.Context                          -- ^ Hypothesis : premises
  , felicityChecks :: [FelicityCheck]              -- ^ One per sentence, in order
  , accommodations :: [(String, DTT.Signature)]    -- ^ Role, constants added
  , positive :: (DTT.ProofSearchQuery, [QT.DTTProofDiagram])
  , negative :: (DTT.ProofSearchQuery, [QT.DTTProofDiagram])
  }

-- | Walks the tree depth first and runs the prover at the end of each path.
-- A path that dead-ends yields the role of the failing sentence.
paths :: QT.Prover
         -> Int   -- ^ How many proof diagrams to keep (a negative value: all)
         -> Discourse
         -> ListT.ListT IO (Either String Result)
paths prover nProof = go [] []
  where
    go _ _ NoSentence = ListT.fromFoldable [Left "(no sentence)"]
    go checks accs (Next sentence branches) = do
      first <- liftIO $ ListT.uncons branches
      case first of
        Nothing -> return $ Left $ role sentence
        Just (branch, more) -> do
          Branch check added rest <- ListT.cons branch more
          let accs' = if null added then accs else (role sentence, added) : accs
          go (check : checks) accs' rest
    go checks accs (Final psqPos psqNeg@(DTT.ProofSearchQuery _ prems _)) = liftIO $ do
      proofs <- ListT.toList $ takeNbest nProof $ prover psqPos
      refutations <- ListT.toList $ takeNbest nProof $ prover psqNeg
      let DTT.ProofSearchQuery _ _ hypo = psqPos
      return $ Right Result {
          answer = answerOf proofs refutations
        , contxt = hypo : prems
        , felicityChecks = reverse checks
        , accommodations = reverse accs
        , positive = (psqPos, proofs)
        , negative = (psqNeg, refutations)
        }
    -- proving both means an inconsistent context (e.g. an accommodated
    -- presupposition contradicting a premise), so neither is reported
    answerOf proofs refutations = case (null proofs, null refutations) of
      (False, True) -> TB.Yes
      (True, False) -> TB.No
      _ -> TB.Unknown

-- | The first path which reaches the prover, as in
-- 'DTS.NaturalLanguageInference.trawlParseResult'.
verdictOf :: [Either String Result] -> Verdict
verdictOf outcomes = case [r | Right r <- outcomes] of
  (r:_) -> Felicitous r
  [] -> Infelicitous $ case outcomes of
          (Left name:_) -> name
          _ -> "(no sentence)"

-- | Runs every path of a problem.
inferAll :: QT.Prover
            -> Int   -- ^ How many type check results to keep per sentence
            -> Int   -- ^ How many proof diagrams to keep
            -> Bool  -- ^ Whether to log the type checking
            -> Translation
            -> IO [Either String Result]
inferAll prover nTypeCheck nProof verbose translation =
  ListT.toList $ paths prover nProof
               $ discourse prover nTypeCheck verbose (signature translation) []
               $ sentences translation

-- | The verdict of a problem.
infer :: QT.Prover
         -> Int   -- ^ How many type check results to keep per sentence
         -> Int   -- ^ How many proof diagrams to keep
         -> Bool  -- ^ Whether to log the type checking
         -> Translation
         -> IO Verdict
infer prover nTypeCheck nProof verbose translation =
  verdictOf <$> inferAll prover nTypeCheck nProof verbose translation

-- | Takes n elements from the top of the list (a negative n: all of them).
-- list-t's 'ListT.take' returns the original list when it turns out to be
-- empty, which runs a failed type check or proof search twice.
takeNbest :: Int -> ListT.ListT IO a -> ListT.ListT IO a
takeNbest n l
  | n >= 0 = go n l
  | otherwise = l
  where
    go k t
      | k <= 0 = ListT.ListT (return Nothing)
      | otherwise = ListT.ListT $ fmap (fmap (\(h, t') -> (h, go (k - 1) t'))) (ListT.uncons t)
