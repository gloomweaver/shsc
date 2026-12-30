{-# LANGUAGE FlexibleContexts, KindSignatures, RankNTypes, ScopedTypeVariables, TypeFamilies, TypeApplications, UndecidableSuperClasses #-}

-- The class says `b ~ Body b P', also for `FunArg b', which is then inside of what it equals.
import Data.Kind (Type)

data P

newtype Expr (p :: Type) = Expr String

newtype Cmd (p :: Type) = Cmd [String]

class (b ~ (Body b) P) => Build b where
  type Body b :: Type -> Type
  type FunArg b :: Type
  withArg :: ((Build (FunArg b)) => r) -> Maybe b -> r
  name :: String -> b
  apply :: b -> FunArg b -> b
  text :: b -> String

instance Build (Expr P) where
  type Body (Expr P) = Expr
  type FunArg (Expr P) = Expr P
  withArg x _ = x
  name = Expr
  apply (Expr f) (Expr x) = Expr (f ++ "(" ++ x ++ ")")
  text (Expr s) = s

instance Build (Cmd P) where
  type Body (Cmd P) = Cmd
  type FunArg (Cmd P) = Expr P
  withArg x _ = x
  name s = Cmd [s]
  apply (Cmd l) (Expr x) = Cmd (l ++ [x])
  text (Cmd l) = unwords l

call :: (Build b) => String -> [String] -> b
call f xs = go (name f) xs
  where
    go b [] = b
    go b (y : ys) = go (one b y) ys

one :: forall b. (Build b) => b -> String -> b
one b y = withArg @b (apply b (wrap (name y))) Nothing

wrap :: (Build b) => b -> b
wrap b = name ("<" ++ text b ++ ">")

main :: IO ()
main = do
  putStrLn (text (call "f" ["x", "y"] :: Expr P))
  putStrLn (text (call "run" ["x", "y"] :: Cmd P))
