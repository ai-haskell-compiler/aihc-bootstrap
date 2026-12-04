{-# LANGUAGE DeriveDataTypeable, GADTs, ScopedTypeVariables, TypeApplications #-}
-- A generic traversal with a pattern guard on eqT for each type it treats
-- apart, local functions in its where, and a let in a guard's body: the
-- shape of capture in AIHC's Aihc.Th.Convert.
module Main where

import Data.Data (Data, gmapQ, gmapT)
import Data.Typeable (eqT, (:~:) (Refl))

data T = TVar String | TApp T T deriving (Data, Show)

data I = I {iForall :: [String], iContext :: [T], iHead :: T} deriving (Data, Show)

data H = Prefix String [String] | Infix String String String [String] deriving (Data, Show)

data D = D {dHead :: H, dBody :: T} deriving (Data, Show)

data Decl = DI I | DD D deriving (Data, Show)

names :: forall s. (Data s) => s -> [String]
names s
  | Just Refl <- eqT @s @T,
    TVar n <- s =
      [n]
  | otherwise = concat (gmapQ names s)

rename :: forall s. (Data s) => [String] -> s -> s
rename scope value
  | Just Refl <- eqT @s @T =
      case value of
        TVar n
          | n `elem` scope -> TVar (n ++ "'")
        _ -> descend scope
  | Just Refl <- eqT @s @I =
      let bound =
            map id (iForall value)
              <> names (iContext value)
              <> names (iHead value)
       in gmapT (rename (bound ++ scope)) value
  | Just Refl <- eqT @s @D = withHead (dHead value)
  | otherwise = descend scope
  where
    descend :: [String] -> s
    descend scope' = gmapT (rename scope') value
    withHead head' = descend (headBinders head' ++ scope)
    headBinders head' =
      case head' of
        Prefix _ binders -> binders
        Infix left _ right rest -> left : right : rest

main :: IO ()
main = do
  print (rename [] (DI (I ["a"] [TVar "b"] (TApp (TVar "a") (TVar "c")))))
  print (rename [] (DD (D (Prefix "f" ["x"]) (TApp (TVar "x") (TVar "y")))))
  print (rename [] (DD (D (Infix "l" "op" "r" ["z"]) (TApp (TVar "r") (TVar "z")))))
  print (names (TApp (TVar "p") (TApp (TVar "q") (TVar "p"))))
