{-|
Copyright   : (c) Koharu Saeki, 2026
Licence     : All right reserved
Maintainer  : Koharu Saeki
Stability   : experimental

Checks that the interpretation of every function has the type which the
types of its categories give: for a function @C1 -> ... -> Cn -> C@ of the
grammar, the interpretation has the type from the types of @C1@, ..., @Cn@ to
the type of @C@ ('GF.ToDTS.categoryType').  Since a tree is interpreted by
applying the interpretations to each other, this makes every tree of a
category @C@ have an interpretation of the type of @C@.

The type checker gives no type to a lambda abstraction over predicates, so a
term is not checked against a function type as it is.  It is applied to
fresh variables of the argument types, a pair is split into its projections,
and the type checker is run on the beta reduced terms, which are of the types
@type@, @entity@ and the unit type.  An underspecified term is replaced with a
fresh variable of its type, after that type is checked: the interpretation is
well typed given a proof of the presupposition.
-}

module StructuralTypes (
  structuralCases
  , rejectionCases
  , lexicalCases
  , lexiconCase
  ) where

import Data.Maybe (isJust)
import Data.Either (lefts)
import qualified ListT                            --list-t
import qualified PGF                              --gf
import qualified DTS.UDTTdeBruijn as U            --lightblue
import qualified DTS.DTTdeBruijn as DTT           --lightblue
import qualified DTS.QueryTypes as QT             --lightblue
import qualified DTS.TypeChecker as TY            --lightblue
import qualified GF.ToDTS as G                    --lightblue

-- | One case for each structural function of 'GF.ToDTS'.
structuralCases :: PGF.PGF -> [(String, IO (Either String ()))]
structuralCases pgf =
  [ ("type_" ++ name, described <$> checkAs pgf name name) | name <- G.structuralFunctions ]

-- | The interpretation of a function against the type of another: each of
-- these must be rejected, which shows that the check is not vacuous.
rejectionCases :: PGF.PGF -> [(String, IO (Either String ()))]
rejectionCases pgf =
  [ ("type_" ++ term ++ "_is_not_" ++ typ, rejected <$> checkAs pgf term typ)
  | (term, typ) <- [ ("PredVP", "DetCN"), ("DetCN", "PredVP"), ("DefArt", "PredVP")
                   , ("UsePN", "UseN"), ("SlashV2a", "UseV"), ("NumSg", "PredVP") ] ]
  where
    -- only a rejection by the type checker counts
    rejected (Left (IllTyped _)) = Right ()
    rejected (Left (Unchecked err)) = Left $ "not checked: " ++ err
    rejected (Right ()) = Left "an ill-typed interpretation was accepted"

-- | One case for each category tag of the content words: the constant has
-- the type of the category, under the signature of 'GF.ToDTS.signatureOf'.
lexicalCases :: [(String, IO (Either String ()))]
lexicalCases = [ ("type_content_word_" ++ tag, lexical tag) | tag <- G.contentTags ]
  where
    lexical tag = case (,,) <$> orLeft "no type for the category" (G.categoryType tag)
                            <*> orLeft "no interpretation" (G.interpret $ PGF.mkCId name)
                            <*> orLeft "unreadable name" (PGF.readExpr name) of
        Left err -> return $ Left err
        Right (typ, term, expr) -> described <$> check (G.signatureOf [expr]) [] term typ
      where name = "word_" ++ tag

-- | The content words of the grammar: the constant of each has the type
-- which its category in the grammar gives, under the signature which
-- 'GF.ToDTS.signatureOf' reads off its tag.  The tag of a word is thus not
-- assumed to be its category.
lexiconCase :: PGF.PGF -> (String, IO (Either String ()))
lexiconCase pgf = ("type_content_words_of_the_grammar", do
  failures <- lefts <$> mapM word contentWords
  return $ case (contentWords, failures) of
    ([], _) -> Left "no content word in the grammar"
    (_, []) -> Right ()
    _ -> Left $ unwords failures)
  where
    contentWords = [ name | name <- map PGF.showCId $ PGF.functions pgf
                          , name `notElem` G.structuralFunctions
                          , isJust $ G.interpret $ PGF.mkCId name ]
    word name = either (\err -> Left $ name ++ " (" ++ describe err ++ ")") Right
                  <$> checkUnder (G.signatureOf [PGF.mkApp (PGF.mkCId name) []]) pgf name name

-- | Why a check fails: the type checker rejects the term, or the check does
-- not reach the type checker.
data Failure = IllTyped String | Unchecked String

describe :: Failure -> String
describe (IllTyped err) = "ill-typed: " ++ err
describe (Unchecked err) = err

described :: Either Failure () -> Either String ()
described = either (Left . describe) Right

-- | Checks the interpretation of one function against the type of another
-- (or of itself).
checkAs :: PGF.PGF -> String -> String -> IO (Either Failure ())
checkAs = checkUnder []

checkUnder :: DTT.Signature -> PGF.PGF -> String -> String -> IO (Either Failure ())
checkUnder sig pgf term typ =
  case (,) <$> functionType pgf typ
           <*> orLeft "no interpretation" (G.interpret $ PGF.mkCId term) of
    Left err -> return $ Left $ Unchecked err
    Right (typ', term') -> check sig [] term' typ'

-- | The type of the interpretation of a function, from its type in the grammar.
functionType :: PGF.PGF -> String -> Either String DTT.Preterm
functionType pgf name = do
  typ <- orLeft (name ++ " is not in the grammar") $ PGF.functionType pgf (PGF.mkCId name)
  let (hypos, result, _) = PGF.unType typ
  args <- mapM (\(_, _, hypo) -> let (_, cat, _) = PGF.unType hypo in typeOf cat) hypos
  res <- typeOf result
  return $ foldr DTT.Pi res args
  where
    typeOf cat = orLeft ("no type for the category " ++ PGF.showCId cat)
                   $ G.categoryType $ PGF.showCId cat

orLeft :: String -> Maybe a -> Either String a
orLeft err = maybe (Left err) Right

-- | Checks a term against a type.  The types of the categories are closed
-- and not dependent, so a type under a binder is used as it is.
check :: DTT.Signature -> DTT.Context -> U.Preterm -> DTT.Preterm -> IO (Either Failure ())
check sig ctx term typ = case typ of
  DTT.Pi a b ->
    check sig (a : ctx) (U.betaReduce $ U.App (U.shiftIndices term 1 0) (U.Var 0)) b
  DTT.Sigma a b -> do
    first <- check sig ctx (U.betaReduce $ U.Proj U.Fst term) a
    case first of
      Left err -> return $ Left err
      Right () -> check sig ctx (U.betaReduce $ U.Proj U.Snd term) b
  _ -> case abstractAsp term of
    Left err -> return $ Left $ Unchecked err
    Right (Just (a, term')) -> case U.toDTT a of
      Nothing -> return $ Left $ Unchecked "an underspecified term within an underspecified term"
      Just a' -> do
        formed <- check sig ctx a DTT.Type
        case formed of
          Left err -> return $ Left err
          Right () -> check sig (a' : ctx) term' typ
    Right Nothing -> do
      diagram <- ListT.head $ TY.typeCheck prover False $ U.Judgment sig ctx term typ
      return $ if isJust diagram
        then Right ()
        else Left $ IllTyped $ show term ++ " : " ++ show typ ++ " in " ++ show ctx
  where prover = TY.nullProver QT.defaultProofSearchSetting

-- | Takes the first underspecified term which is not under a binder out of a
-- term: the term is shifted by one, and the underspecified term becomes the
-- variable 0.  Returns the type of that variable and the new term.
abstractAsp :: U.Preterm -> Either String (Maybe (U.Preterm, U.Preterm))
abstractAsp term =
  fmap (\(a, m) -> (U.shiftIndices a (-1) 0, m)) <$> go (U.shiftIndices term 1 0)
  where
    go m = case m of
      U.Asp a -> Right $ Just (a, U.Var 0)
      U.App f x -> firstOf U.App f x
      U.Pair x y -> firstOf U.Pair x y
      U.Eq a x y -> firstOf (U.Eq a) x y
      U.Proj s x -> (fmap . fmap) (U.Proj s) <$> go x
      U.Pi a b -> underBinder U.Pi a b
      U.Sigma a b -> underBinder U.Sigma a b
      _ | hasAsp m -> Left "an underspecified term under a binder"
        | otherwise -> Right Nothing
    firstOf f x y = do
      found <- go x
      case found of
        Just (a, x') -> Right $ Just (a, f x' y)
        Nothing -> (fmap . fmap) (f x) <$> go y
    underBinder f a b = do
      found <- go a
      case found of
        Just (t, a') -> Right $ Just (t, f a' b)
        Nothing | hasAsp b -> Left "an underspecified term under a binder"
                | otherwise -> Right Nothing

hasAsp :: U.Preterm -> Bool
hasAsp term = case term of
  U.Asp _ -> True
  U.Pi a b -> hasAsp a || hasAsp b
  U.Lam m -> hasAsp m
  U.App m n -> hasAsp m || hasAsp n
  U.Not m -> hasAsp m
  U.Sigma a b -> hasAsp a || hasAsp b
  U.Pair m n -> hasAsp m || hasAsp n
  U.Proj _ m -> hasAsp m
  U.Disj a b -> hasAsp a || hasAsp b
  U.Iota _ m -> hasAsp m
  U.Unpack p l m n -> any hasAsp [p, l, m, n]
  U.Succ m -> hasAsp m
  U.Natrec p n e f -> any hasAsp [p, n, e, f]
  U.Eq a m n -> any hasAsp [a, m, n]
  U.Refl a m -> hasAsp a || hasAsp m
  U.Idpeel p e r -> any hasAsp [p, e, r]
  U.Lamvec m -> hasAsp m
  U.Appvec _ m -> hasAsp m
  U.Ann m _ -> hasAsp m
  _ -> False
