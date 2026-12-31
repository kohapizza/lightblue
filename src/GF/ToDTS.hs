{-|
Copyright   : (c) Koharu Saeki, 2026
Licence     : All right reserved
Maintainer  : Koharu Saeki
Stability   : experimental

Translation from GF abstract syntax trees (@PGF.Expr@) into UDTT preterms.
The types of the categories are those of 'categoryType':

@
  PN                      Entity
  N, CN, VP, Comp         Entity -> type
  A, AP, RCl, RS          Entity -> type
  RP                      (Entity -> type) -> Entity -> type
  NP                      (Entity -> type) x ((Entity -> type) -> type)
  Det, Quant              (Entity -> type) -> (Entity -> type) -> type
  V2, Prep                Entity -> Entity -> type
  VV                      (Entity -> type) -> Entity -> type
  VPSlash                 NP -> Entity -> type
  Cl, S, Phr              type
  Num, Pol, Temp          ignored
@
-}

module GF.ToDTS (
  -- * Errors
  TranslationError(..)
  -- * Translation
  , gfToDts
  , interpret
  -- * Signature
  , signatureOf
  -- * Types of the categories
  , categoryType
  , structuralFunctions
  , contentTags
  ) where

import qualified Data.Map as M
import qualified Data.Text.Lazy as T
import qualified PGF
import qualified DTS.UDTTdeBruijn as U
import qualified DTS.UDTTwithName as UwN
import qualified DTS.DTTdeBruijn as DTT

-- | Reasons why an abstract syntax tree cannot be translated.
data TranslationError =
  UnsupportedFunction String    -- ^ An RGL abstract function with no interpretation (name/arity)
  | MalformedTree String        -- ^ A tree which is not an application of an abstract function
  deriving (Eq, Show)

-- | Translates a GF abstract syntax tree into a UDTT preterm.
gfToDts :: PGF.Expr -> Either TranslationError U.Preterm
gfToDts expr = U.betaReduce <$> translate expr

translate :: PGF.Expr -> Either TranslationError U.Preterm
translate expr = case PGF.unApp expr of
  Nothing -> Left $ MalformedTree $ PGF.showExpr [] expr
  Just (fun, args) -> case interpret fun of
    Nothing -> Left $ UnsupportedFunction $
                 PGF.showCId fun ++ "/" ++ show (length args)
    Just meaning -> foldl U.App meaning <$> mapM translate args

-- | The interpretation of an abstract function, if the fragment covers it.
interpret :: PGF.CId -> Maybe U.Preterm
interpret cid = case M.lookup name structural of
  Just meaning -> Just $ UwN.toDeBruijn [] meaning
  Nothing -> lexical name
  where name = PGF.showCId cid

-- | The names of the structural functions which have an interpretation.
structuralFunctions :: [String]
structuralFunctions = M.keys structural

-- | The type of the interpretations of a category.  The interpretation of a
-- function @C1 -> ... -> Cn -> C@ has the type from the types of @C1@, ...,
-- @Cn@ to the type of @C@; the test suite checks this for every function.
categoryType :: String -> Maybe DTT.Preterm
categoryType cat
  | cat == "PN" = Just DTT.Entity
  | cat `elem` ["N", "CN", "VP", "Comp", "A", "AP", "AdA", "Adv", "Ord", "RCl", "RS", "SC", "V"] =
      Just predicate
  | cat `elem` ["N2", "A2", "V2", "Prep"] = Just $ DTT.Pi DTT.Entity predicate
  | cat == "V3" = Just $ DTT.Pi DTT.Entity $ DTT.Pi DTT.Entity predicate
  | cat `elem` ["RP", "VV"] = Just $ DTT.Pi predicate predicate
  | cat == "NP" = Just nounPhrase
  | cat `elem` ["Det", "Quant"] = Just $ DTT.Pi predicate $ DTT.Pi predicate DTT.Type
  | cat == "Predet" = Just $ DTT.Pi nounPhrase nounPhrase
  | cat == "VPSlash" = Just $ DTT.Pi nounPhrase predicate
  | cat `elem` ["Cl", "S", "Phr"] = Just DTT.Type
  -- ignored categories: their interpretations are the unit term
  | cat `elem` ["Num", "Card", "Numeral", "Pol", "Temp"] = Just DTT.Top
  | otherwise = Nothing
  where
    predicate = DTT.Pi DTT.Entity DTT.Type
    -- the restrictor, paired with the generalized quantifier
    nounPhrase = DTT.Sigma predicate $ DTT.Pi predicate DTT.Type

-- | The interpretation of the structural functions of the grammar.
structural :: M.Map String UwN.Preterm
structural = M.fromList [
  -- phrases and clauses
  ("Sentence", lam s (var s))                                    -- S -> Phr
  , ("UseCl", lam t $ lam pl $ lam c $ var c)                    -- Temp -> Pol -> Cl -> S
  , ("PredVP", lam np $ lam vp $                                 -- NP -> VP -> Cl
      app (UwN.Proj UwN.Snd (var np)) (var vp))
  -- noun phrases
  , ("UseN", lam p $ var p)                                      -- N -> CN
  , ("DetCN", lam d $ lam p $                                    -- Det -> CN -> NP
      UwN.Pair (var p) (app (var d) (var p)))
  , ("UsePN", lam x $ UwN.Pair                                   -- PN -> NP
      (lam y (UwN.Eq UwN.Entity (var y) (var x)))
      (lam p (app (var p) (var x))))
  , ("DetQuant", lam q $ lam n $ var q)                          -- Quant -> Num -> Det
  , ("IndefArt", lam p $ lam q $                                 -- Quant
      UwN.Sigma x UwN.Entity (UwN.Sigma u (app (var p) (var x)) (app (var q) (var x))))
  -- the presupposition is an underspecified term, resolved in 'GF.Inference'
  , ("DefArt", lam p $ lam q $                                   -- Quant
      app (var q) (UwN.Proj UwN.Fst
        (UwN.Asp (UwN.Sigma x UwN.Entity (app (var p) (var x))))))
  , ("somePl_Det", lam p $ lam q $                               -- Det
      UwN.Sigma x UwN.Entity (UwN.Sigma u (app (var p) (var x)) (app (var q) (var x))))
  , ("someSg_Det", lam p $ lam q $                               -- Det
      UwN.Sigma x UwN.Entity (UwN.Sigma u (app (var p) (var x)) (app (var q) (var x))))
  , ("no_Quant", negUniversal)                                   -- Quant
  , ("every_Det", universal)                                     -- Det
  -- "both" and "neither" drop their presupposition of exactly two
  , ("both_Det", universal), ("each_Det", universal)             -- Det
  -- cardinality determiners are approximated existentially (counts are lost)
  , ("many_Det", existential), ("several_Det", existential)      -- Det
  , ("a_few_Det", existential), ("a_lot_of_Det", existential)    -- Det
  , ("neither_Det", negUniversal)                                -- Det
  -- adjectival modification, read intersectively
  , ("PositA", lam a $ var a)                                    -- A -> AP
  , ("AdjCN", lam a $ lam p $ lam x $                            -- AP -> CN -> CN
      UwN.Sigma u (app (var a) (var x)) (app (var p) (var x)))
  , ("AdAP", lam a $ lam p $ lam x $                             -- AdA -> AP -> AP
      UwN.Sigma u (app (var a) (var x)) (app (var p) (var x)))
  , ("PositAdvAdj", lam a $ var a)                               -- A -> Adv
  , ("AdvCN", lam p $ lam a $ lam x $                            -- CN -> Adv -> CN
      UwN.Sigma u (app (var p) (var x)) (app (var a) (var x)))
  , ("AdvAP", lam p $ lam a $ lam x $                            -- AP -> Adv -> AP
      UwN.Sigma u (app (var p) (var x)) (app (var a) (var x)))
  , ("DetNP", lam d $ UwN.Pair                                   -- Det -> NP
      (lam y UwN.Top) (app (var d) (lam y UwN.Top)))
  , ("AdvNP", lam np $ lam a $ UwN.Pair                          -- NP -> Adv -> NP
      (lam x (UwN.Sigma u (app (UwN.Proj UwN.Fst (var np)) (var x)) (app (var a) (var x))))
      (lam q (app (UwN.Proj UwN.Snd (var np)) (lam x
        (UwN.Sigma u (app (var a) (var x)) (app (var q) (var x)))))))
  -- PROTOTYPE: the possessor is dropped, since nested @ terms defeat
  -- accommodation ("the world's greatest tenor" = "the greatest tenor")
  , ("GenNP", lam np $ lam p $ lam q $                           -- NP -> Quant
      app (var q) (UwN.Proj UwN.Fst
        (UwN.Asp (UwN.Sigma x UwN.Entity (app (var p) (var x))))))
  , ("DetQuantOrd", lam d $ lam n $ lam o $ lam p $              -- Quant -> Num -> Ord -> Det
      app (var d) (lam x (UwN.Sigma u (app (var o) (var x)) (app (var p) (var x)))))
  -- PROTOTYPE: the superlative is read as its positive
  , ("OrdSuperl", lam a $ var a)                                 -- A -> Ord
  -- all_Predet rebuilds universal force from the restrictor (π₁ of the NP);
  -- "at least" and "most" keep the reading of their noun phrase
  , ("PredetNP", lam d $ lam np $ app (var d) (var np))          -- Predet -> NP -> NP
  , ("all_Predet", lam np $ UwN.Pair                             -- Predet
      (UwN.Proj UwN.Fst (var np))
      (app universal (UwN.Proj UwN.Fst (var np))))
  , ("at_least_Predet", lam np $ var np)                         -- Predet
  , ("most_Predet", lam np $ var np)                             -- Predet
  -- relative clauses, read intersectively
  , ("IdRP", lam p $ var p)                                      -- RP
  , ("RelVP", lam r $ lam vp $ app (var r) (var vp))             -- RP -> VP -> RCl
  , ("UseRCl", lam t $ lam pl $ lam c $ var c)                   -- Temp -> Pol -> RCl -> RS
  , ("RelCN", lam p $ lam c $ lam x $                            -- CN -> RS -> CN
      UwN.Sigma u (app (var p) (var x)) (app (var c) (var x)))
  -- verb phrases
  , ("UseComp", lam co $ var co)                                 -- Comp -> VP
  , ("CompCN", lam p $ var p)                                    -- CN -> Comp
  , ("CompAP", lam a $ var a)                                    -- AP -> Comp
  , ("CompAdv", lam a $ var a)                                   -- Adv -> Comp
  , ("ExistNP", lam np $                                         -- NP -> Cl
      app (UwN.Proj UwN.Snd (var np)) (lam x UwN.Top))
  , ("PrepNP", lam p $ lam np $ lam x $                          -- Prep -> NP -> Adv
      app (UwN.Proj UwN.Snd (var np)) (lam y (app (app (var p) (var y)) (var x))))
  , ("MassNP", lam n $ UwN.Pair (var n) (lam q $                 -- CN -> NP
      UwN.Sigma x UwN.Entity (UwN.Sigma u (app (var n) (var x)) (app (var q) (var x)))))
  , ("SlashV2a", lam v $ lam np $ lam x $                        -- V2 -> VPSlash
      app (UwN.Proj UwN.Snd (var np)) (lam y (app (app (var v) (var y)) (var x))))
  , ("ComplSlash", lam vs $ lam np $ app (var vs) (var np))      -- VPSlash -> NP -> VP
  , ("UseV", lam v $ var v)                                      -- V -> VP
  , ("Slash3V3", lam v $ lam np $ lam q $ lam x $                -- V3 -> NP -> VPSlash
      app (UwN.Proj UwN.Snd (var q)) (lam y (app (UwN.Proj UwN.Snd (var np)) (lam z
        (app (app (app (var v) (var y)) (var z)) (var x))))))
  , ("CompNP", lam np $ lam x $                                  -- NP -> Comp
      app (UwN.Proj UwN.Snd (var np)) (lam y (UwN.Eq UwN.Entity (var y) (var x))))
  -- "the results published" = results which someone published
  , ("PPartNP", lam np $ lam v $ UwN.Pair                        -- NP -> V2 -> NP
      (lam x (UwN.Sigma u (app (UwN.Proj UwN.Fst (var np)) (var x))
        (UwN.Sigma y UwN.Entity (app (app (var v) (var x)) (var y)))))
      (lam q (app (UwN.Proj UwN.Snd (var np)) (lam x (UwN.Sigma u
        (UwN.Sigma y UwN.Entity (app (app (var v) (var x)) (var y)))
        (app (var q) (var x)))))))
  , ("ComplVV", lam v $ lam vp $ app (var v) (var vp))           -- VV -> VP -> VP
  -- without events, the adverb is predicated of the subject
  , ("AdvVP", lam vp $ lam a $ lam x $                           -- VP -> Adv -> VP
      UwN.Sigma u (app (var vp) (var x)) (app (var a) (var x)))
  -- tense and aspect are ignored; intensional VVs (want_VV) are left out
  , ("use_VV", lam vp $ var vp)                                  -- VV
  -- PROTOTYPE: "can P" is read as P, which overgenerates
  , ("can_VV", lam vp $ var vp)                                  -- VV
  -- PROTOTYPE: "the right to P" applies P to the right itself
  , ("EmbedVP", lam vp $ var vp)                                 -- VP -> SC
  , ("ComplN2", lam n $ lam np $ lam x $                         -- N2 -> NP -> CN
      app (UwN.Proj UwN.Snd (var np)) (lam y (app (app (var n) (var y)) (var x))))
  , ("SentCN", lam n $ lam c $ lam x $                           -- CN -> SC -> CN
      UwN.Sigma u (app (var n) (var x)) (app (var c) (var x)))
  -- number, polarity and tense are ignored (no generic plurals, e.g. 013)
  , ("NumSg", UwN.Unit)
  , ("NumPl", UwN.Unit)
  -- PROTOTYPE: "three N" is read existentially, sound only as a lower
  -- bound; at_most is left unsupported since it would be unsound
  , ("NumCard", lam n $ UwN.Unit)
  , ("NumNumeral", lam n $ UwN.Unit)
  , ("N_two", UwN.Unit), ("N_three", UwN.Unit), ("N_ten", UwN.Unit)
  , ("PPos", UwN.Unit)
  , ("Past", UwN.Unit)
  , ("Present", UwN.Unit)
  , ("Future", UwN.Unit)
  ]

existential :: UwN.Preterm
existential = lam p $ lam q $
  UwN.Sigma x UwN.Entity (UwN.Sigma u (app (var p) (var x)) (app (var q) (var x)))

-- | (u:(x:entity) × p(x)) → q(π1 u)
universal :: UwN.Preterm
universal = lam p $ lam q $
  UwN.Pi u (UwN.Sigma x UwN.Entity (app (var p) (var x)))
    (app (var q) (UwN.Proj UwN.Fst (var u)))

-- | (u:(x:entity) × p(x)) → q(π1 u) → ⊥
negUniversal :: UwN.Preterm
negUniversal = lam p $ lam q $
  UwN.Pi u (UwN.Sigma x UwN.Entity (app (var p) (var x)))
    (UwN.Pi y (app (var q) (UwN.Proj UwN.Fst (var u))) UwN.Bot)

-- | The signature of the constants introduced by the given trees.  The
-- arity of a content word is read off its category tag (@win_V2@ is two place).
signatureOf :: [PGF.Expr] -> DTT.Signature
signatureOf exprs = M.toList $ M.fromList $
  [ ("of", nPlacePred 2) ] ++
  [ (T.pack stem, typ)
  | name <- concatMap names exprs
  , (stem, tag) <- maybe [] (:[]) (splitTag name)
  , typ <- maybe [] (:[]) (lookup tag types) ]
  where
    names expr = case PGF.unApp expr of
                   Just (fun, args) -> PGF.showCId fun : concatMap names args
                   Nothing -> []
    types = [("PN", DTT.Entity)
            ,("N", nPlacePred 1), ("A", nPlacePred 1)
            ,("V", nPlacePred 1), ("Adv", nPlacePred 1)
            ,("AdA", nPlacePred 1), ("VP", nPlacePred 1)
            ,("N2", nPlacePred 1)  -- decomposed: the bare noun plus "of"
            ,("A2", nPlacePred 2), ("V2", nPlacePred 2)
            ,("Prep", nPlacePred 2)
            ,("V3", nPlacePred 3)]
    nPlacePred k = iterate (DTT.Pi DTT.Entity) DTT.Type !! k

-- | Splits @win_V2@ into the stem and the category tag.
splitTag :: String -> Maybe (String, String)
splitTag name = case break (== '_') (reverse name) of
  (revTag, '_':revStem) -> Just (reverse revStem, reverse revTag)
  _ -> Nothing

-- | Content words are interpreted as constants of the same name.  A
-- relational noun is decomposed into the bare noun and a generic "of"
-- relation, so that its N and N2 readings share a constant.
lexical :: String -> Maybe U.Preterm
lexical name = case splitTag name of
  Just (stem, "N2") -> Just $ U.Lam $ U.Lam $
    U.Sigma (U.App (U.Con (T.pack stem)) (U.Var 0))
            (U.App (U.App (U.Con "of") (U.Var 1)) (U.Var 2))
  Just (stem, tag) | tag `elem` contentTags -> Just $ U.Con $ T.pack stem
  _ -> Nothing

-- | The category tags of the content words.
contentTags :: [String]
contentTags = ["N", "N2", "A", "A2", "V", "V2", "V3", "PN", "Adv", "AdA", "Prep", "VP"]

-- variable names, kept distinct within each interpretation

a, c, co, d, n, np, o, p, pl, q, r, s, t, u, v, vp, vs, x, y, z :: UwN.VarName
a = UwN.VarName 'a' 0
c = UwN.VarName 'c' 0
r = UwN.VarName 'r' 0
co = UwN.VarName 'C' 0
d = UwN.VarName 'd' 0
n = UwN.VarName 'n' 0
np = UwN.VarName 'N' 0
o = UwN.VarName 'o' 0
p = UwN.VarName 'p' 0
pl = UwN.VarName 'l' 0
q = UwN.VarName 'q' 0
s = UwN.VarName 's' 0
t = UwN.VarName 't' 0
u = UwN.VarName 'u' 0
v = UwN.VarName 'v' 0
vp = UwN.VarName 'V' 0
vs = UwN.VarName 'S' 0
x = UwN.VarName 'x' 0
y = UwN.VarName 'y' 0
z = UwN.VarName 'z' 0

lam :: UwN.VarName -> UwN.Preterm -> UwN.Preterm
lam = UwN.Lam

var :: UwN.VarName -> UwN.Preterm
var = UwN.Var

app :: UwN.Preterm -> UwN.Preterm -> UwN.Preterm
app = UwN.App
