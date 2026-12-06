{-# LANGUAGE GADTs, KindSignatures, DataKinds #-}
{-# LANGUAGE LambdaCase #-}

module SpecialConstants where

import Dedukti.AbsDedukti
import DeduktiOperations
import Informath
import CommonConcepts (SCat, mainCats, lookupConstantFull)

import PGF
import qualified Data.Set as S

-- special constants that don't belong to lexical categories

---- TODO: apply to all conversions, not just Dedukti2MathCore

lambdaFlatten :: Exp -> (Exp, [Either Bind Exp])
lambdaFlatten exp = case splitApp exp of
  (f@(EIdent _), xs) -> (f, concatMap flatten xs)
  _ -> (exp, [])
 where
   flatten :: Exp -> [Either Bind Exp] 
   flatten exp = case splitAbs exp of
     (xs, body) -> map Left xs ++ [Right body]

data CallBacks =  CallBacks {
  callBind :: Bind -> Expr,
  callIdent :: Exp -> Expr,
  callExp  :: Exp -> Expr,
  callKind  :: Exp -> Expr,
  callProp  :: Exp -> Expr,
  callProof :: Exp -> Expr,
  callTerm :: Exp -> Expr
  }

convertArg ::  CallBacks -> (String, Either Bind Exp) -> Expr
convertArg callbacks arg = case arg of
  (_, Left bind) -> callBind callbacks bind
  ("Exp", Right exp) -> callExp callbacks exp
  ("Kind", Right exp) -> callKind callbacks exp
  ("Prop", Right exp) -> callProp callbacks exp
  ("Proof", Right exp) -> callProof callbacks exp
  ("Ident", Right exp) -> callIdent callbacks exp
  ("Term", Right exp) -> callTerm callbacks exp
  (_, Right exp) -> callExp callbacks exp ---- ??

specialDedukti2Informath :: CallBacks -> Exp -> Maybe (Expr, SCat)
specialDedukti2Informath callbacks exp = case splitApp exp of
  (EIdent (QIdent s), plain) -> case lookupConstantFull s of
    -- only when fully applied: an unapplied 'not' (Injective not) has no tree of its category
    Just (cat, fun, argcats, _) | S.member cat mainCats && length args >= length argcats ->
      return (mkApp (mkCId fun) (map (convertArg callbacks) (zip argcats args)), cat)
     where
      -- a lambda argument is split into its variables and body only for a
      -- function that binds variables (an Ident argument: \exists! x. P);
      -- otherwise it is one argument (times_Term : Term -> Term -> Term
      -- applied to x => f x, a function as a factor)
      args = if elem "Ident" argcats then snd (lambdaFlatten exp) else map Right plain
    _ -> Nothing
  _ -> Nothing

--- this should be on a more general level

gExps :: [GExp] -> GExps
gExps exps = case exps of
  [exp] -> GOneExps exp
  _ -> GManyExps (GListExp exps)
