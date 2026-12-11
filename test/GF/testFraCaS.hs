{-# LANGUAGE OverloadedStrings #-}

{-|
Copyright   : (c) Koharu Saeki, 2026
Licence     : All right reserved
Maintainer  : Koharu Saeki
Stability   : experimental

End-to-end tests of the GF pipeline over the FraCaS treebank: each problem is
loaded, translated with 'GF.ToDTS.gfToDts', and run through 'GF.Inference.infer'
with the wani prover, and the verdict is compared with the expectation below.

The treebank is distributed separately under GPL v3, so its location is taken
from the environment, as in the @gf@ command of the lightblue executable:

* @FRACAS_TREEBANK@ — path of @FraCaSBankI.gf@
* @FRACAS_XML@ — path of @fracas.xml@

When either variable is unset the suite reports those tests as skipped, so
that @stack test@ stays green on machines without the treebank.  The tests of
'GF.Accommodation' on the examples of the DTS book need no treebank.
-}

module Main where

import Data.List (find, isInfixOf)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import qualified System.IO as S
import qualified Data.Text.Lazy as T              --text
import qualified ListT                            --list-t
import qualified PGF                              --gf
import qualified DTS.UDTTdeBruijn as U            --lightblue
import qualified DTS.DTTdeBruijn as DTT           --lightblue
import qualified DTS.QueryTypes as QT             --lightblue
import qualified DTS.NaturalLanguageInference as NLI --lightblue
import qualified GF.Inference as GFI              --lightblue
import qualified GF.TreebankLoader as GFTB        --lightblue
import qualified GF.Accommodation as Acc          --lightblue
import qualified GF.ToDTS as ToDTS                --lightblue

-- | A test case: a problem of the treebank and the verdict wani must reach.
-- The expectation is the gold answer of @fracas.xml@, written out here so that
-- a change of the gold data cannot silently weaken the suite.
data Case = Case {
  caseName :: String
  , caseProblem :: Int
  , expected :: GFTB.Answer
  }

cases :: [Case]
cases = [
  Case { caseName = "fracas_022", caseProblem = 22, expected = GFTB.Unknown }
  , Case { caseName = "fracas_023", caseProblem = 23, expected = GFTB.Yes }
  , Case { caseName = "fracas_029", caseProblem = 29, expected = GFTB.Yes }
  , Case { caseName = "fracas_038", caseProblem = 38, expected = GFTB.No }
  , Case { caseName = "fracas_039", caseProblem = 39, expected = GFTB.Unknown }
  , Case { caseName = "fracas_045", caseProblem = 45, expected = GFTB.Unknown }
  , Case { caseName = "fracas_049", caseProblem = 49, expected = GFTB.Yes }
  , Case { caseName = "fracas_053", caseProblem = 53, expected = GFTB.Unknown }
  , Case { caseName = "fracas_054", caseProblem = 54, expected = GFTB.Unknown }
  , Case { caseName = "fracas_055", caseProblem = 55, expected = GFTB.Yes }
  , Case { caseName = "fracas_065", caseProblem = 65, expected = GFTB.Unknown }
  , Case { caseName = "fracas_070", caseProblem = 70, expected = GFTB.No }
  , Case { caseName = "fracas_071", caseProblem = 71, expected = GFTB.Unknown }
  ]

-- | The proof search runs with the defaults of the @gf@ command of
-- @lightblueMain@, so that a test failure is reproducible from the shell with
-- @lightblue gf --problem N@.
prover :: QT.Prover
prover = NLI.getProver NLI.Wani $ QT.defaultProofSearchSetting {
  QT.maxDepth = Just 5
  , QT.maxTime = Just 100000
  }

main :: IO ()
main = do
  S.hSetBuffering S.stdout S.NoBuffering
  units <- mapM report $ [ (name, return outcome) | (name, outcome) <- closureCases ++ translationCases ]
                         ++ [("accommodation_784", accommodation784)]
  treebank <- lookupEnv "FRACAS_TREEBANK"
  answers <- lookupEnv "FRACAS_XML"
  fracas <- case (,) <$> treebank <*> answers of
    Nothing -> do
      putStrLn $ "SKIP: set FRACAS_TREEBANK and FRACAS_XML to run "
                 ++ "the FraCaS tests (" ++ show (length cases + 1)
                 ++ " cases skipped)"
      return []
    Just (treebankPath, xmlPath) -> do
      problems <- GFTB.loadFraCaS treebankPath xmlPath
      mapM report $ [ (caseName c, runCase problems c) | c <- cases ]
                    ++ [("fracas_053_accommodation", accommodation053 problems)]
  let results = units ++ fracas
  case [err | Left err <- results] of
    [] -> putStrLn $ show (length results) ++ " case(s) passed"
    errs -> do
      putStrLn $ show (length errs) ++ " of " ++ show (length results)
                 ++ " case(s) failed"
      exitFailure
  where
    report (name, run) = do
      putStr $ name ++ ": "
      outcome <- run
      putStrLn $ either ("FAIL: " ++) (const "ok") outcome
      return outcome

-- | (788b) of the DTS book: the king of a nation @w@, where @w@ is bound.
kingOf :: Int -> DTT.Preterm
kingOf w = DTT.Sigma DTT.Entity $ DTT.Sigma (DTT.App (DTT.Con "king") (DTT.Var 0))
             $ DTT.App (DTT.App (DTT.Con "of") (DTT.Var 1)) (DTT.Proj DTT.Fst (DTT.Var (w + 2)))

nation :: DTT.Preterm
nation = DTT.Sigma DTT.Entity $ DTT.App (DTT.Con "nation") (DTT.Var 0)

-- | Every nation has a king.
everyNationHasAKing :: DTT.Preterm
everyNationHasAKing = DTT.Pi nation (kingOf 0)

closureCases :: [(String, Either String ())]
closureCases = [
  ("piClosure_784", Acc.piClosure [nation] (kingOf 0) `shouldBe` everyNationHasAKing)
  , ("piClosure_784_unused_entries",
     Acc.piClosure [DTT.Entity, nation, DTT.Entity] (kingOf 1) `shouldBe` everyNationHasAKing)
  , ("piClosure_closed",
     Acc.piClosure [DTT.Entity, nation] nation `shouldBe` nation)
  , ("piClosure_indirect_dependency",
     Acc.piClosure [DTT.Top, isNation 0, DTT.Entity] (certified 1)
       `shouldBe` DTT.Pi DTT.Entity (DTT.Pi (isNation 0) (certified 0)))
  ]
  where
    isNation i = DTT.App (DTT.Con "nation") (DTT.Var i)
    certified i = DTT.App (DTT.Con "certified") (DTT.Var i)
    shouldBe actual expectation
      | actual == expectation = Right ()
      | otherwise = Left $ "expected " ++ show expectation ++ " but got " ++ show actual

-- | Translations which need no treebank.
translationCases :: [(String, Either String ())]
translationCases = [
  -- 317: "No two representatives have read it at the same time."
  ("fracas_317_no_two_unsupported",
   case translated "DetCN (DetQuant no_Quant (NumCard (NumNumeral N_two))) (UseN representative_N)" of
     Just (Left (ToDTS.UnsupportedFunction _)) -> Right ()
     other -> Left $ "expected an unsupported function but got " ++ show other)
  , ("no_singular_supported",
     case translated "DetCN (DetQuant no_Quant NumSg) (UseN representative_N)" of
       Just (Right _) -> Right ()
       other -> Left $ "expected a translation but got " ++ show other)
  -- 147: "Bill didn't [speak to Mary on Monday]", with a plain verb phrase
  , ("fracas_147_negated_clause",
     case translated "Sentence (UseCl Past PNeg (PredVP (UsePN bill_PN) (UseV sing_V)))" of
       Just (Right t) | t == U.Pi (U.App (U.Con "sing") (U.Con "bill")) U.Bot -> Right ()
       other -> Left $ "expected sing(bill) -> Bot but got " ++ show other)
  , ("negation_scopes_over_subject",
     case translated "Sentence (UseCl Past PNeg (PredVP (DetCN every_Det (UseN delegate_N)) (UseV sing_V)))" of
       Just (Right (U.Pi (U.Pi _ _) U.Bot)) -> Right ()
       other -> Left $ "expected (every ...) -> Bot but got " ++ show other)
  , ("negated_relative_clause",
     case translated "DetCN (DetQuant IndefArt NumSg) (RelCN (UseN tenor_N) (UseRCl Present PNeg (RelVP IdRP (UseV sing_V))))" of
       Just (Right t) | "¬(sing" `isInfixOf` show t -> Right ()
       other -> Left $ "expected a negated restriction but got " ++ show other)
  ]
  where translated s = ToDTS.gfToDts <$> PGF.readExpr s

-- | (784) without the presupposition of "its": no nation cherishes its king.
-- The proof search for the king fails under the bound nation, so that
-- "every nation has a king" is added to the signature.
accommodation784 :: IO (Either String ())
accommodation784 = case GFI.discourse prover 1 False sig [] [sentence] of
  GFI.Next _ branches -> do
    first <- ListT.head branches
    return $ case first of
      Nothing -> Left "the felicity check failed"
      Just branch
        | GFI.branchAccommodated branch == [(Acc.constantName 1, everyNationHasAKing)] -> Right ()
        | otherwise -> Left $ "accommodated " ++ show (GFI.branchAccommodated branch)
  _ -> return $ Left "no sentence to check"
  where
    sig = [ ("nation", predicate 1), ("king", predicate 1)
          , ("of", predicate 2), ("cherish", predicate 2) ]
    predicate k = foldr (const $ DTT.Pi DTT.Entity) DTT.Type [1 .. (k :: Int)]
    sentence = GFI.Sentence {
      GFI.role = "Premise 1"
      , GFI.tree = PGF.mkStr "No nation cherishes its king."
      , GFI.preterm = U.Pi (U.toUDTT nation) $ U.Pi
          (U.App (U.App (U.Con "cherish") (U.Proj U.Fst (U.Asp (U.toUDTT (kingOf 0)))))
                 (U.Proj U.Fst (U.Var 0)))
          U.Bot
      }

-- | The hypothesis of 053 takes "the residents of western countries" from
-- the constant which the first premise added, and adds only "the right".
accommodation053 :: [GFTB.Problem] -> IO (Either String ())
accommodation053 problems =
  case find ((== 53) . GFTB.problemId) problems of
    Nothing -> return $ Left "no problem numbered 53"
    Just problem -> case GFI.translateProblem problem of
      Left err -> return $ Left $ "translation failed: " ++ err
      Right translation -> do
        verdict <- GFI.infer prover 1 1 False translation
        return $ case verdict of
          GFI.Infelicitous name -> Left $ "the felicity check of " ++ name ++ " failed"
          GFI.Felicitous result
            | added /= [("Premise 1", [first]), ("Hypothesis", [Acc.constantName 2])] ->
                Left $ "accommodated " ++ show added
            | not (any (isInfixOf (T.unpack first) . show) hypo) ->
                Left "the hypothesis does not use the constant of the first premise"
            | otherwise -> Right ()
            where
              first = Acc.constantName 1
              added = [ (name, map fst constants) | (name, constants) <- GFI.accommodations result ]
              hypo = take 1 $ GFI.contxt result

-- | Runs one problem end to end.  'Left' describes the failure.
runCase :: [GFTB.Problem] -> Case -> IO (Either String ())
runCase problems c =
  case find ((== caseProblem c) . GFTB.problemId) problems of
    Nothing -> return $ Left $ "no problem numbered " ++ show (caseProblem c)
    Just problem -> case GFI.translateProblem problem of
      Left err -> return $ Left $ "translation failed: " ++ err
      Right translation -> do
        verdict <- GFI.infer prover 1 1 False translation
        return $ case verdict of
          GFI.Infelicitous name ->
            Left $ "the felicity check of " ++ name ++ " failed"
          GFI.Felicitous result
            | GFI.answer result == expected c -> Right ()
            | otherwise -> Left $ "expected " ++ show (expected c)
                                  ++ " but inferred "
                                  ++ show (GFI.answer result)
