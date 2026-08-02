{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Main where

import Data.Kind (Type)

--------------------------------------------------------------------------------
-- Types of the embedded language
--------------------------------------------------------------------------------

data Ty
  = TInt
  | TBool
  | TFun Ty Ty

type family Interpret (t :: Ty) :: Type where
  Interpret 'TInt = Integer
  Interpret 'TBool = Bool
  Interpret ('TFun a b) = Interpret a -> Interpret b

--------------------------------------------------------------------------------
-- Typed variable context
--------------------------------------------------------------------------------

data Context
  = Empty
  | Context :> Ty

infixl 5 :>

data Var (ctx :: Context) (t :: Ty) where
  VZ :: Var (ctx ':> t) t
  VS :: Var ctx t -> Var (ctx ':> s) t

deriving instance Show (Var ctx t)

--------------------------------------------------------------------------------
-- Runtime environment
--------------------------------------------------------------------------------

data Env (ctx :: Context) where
  ENil :: Env 'Empty
  ECons :: Interpret t -> Env ctx -> Env (ctx ':> t)

lookupVar :: Var ctx t -> Env ctx -> Interpret t
lookupVar VZ (ECons value _) = value
lookupVar (VS variable) (ECons _ rest) = lookupVar variable rest

--------------------------------------------------------------------------------
-- Statically typed abstract syntax tree
--------------------------------------------------------------------------------

data Expr (ctx :: Context) (t :: Ty) where
  IntLit :: Integer -> Expr ctx 'TInt
  BoolLit :: Bool -> Expr ctx 'TBool

  Add :: Expr ctx 'TInt -> Expr ctx 'TInt -> Expr ctx 'TInt
  Sub :: Expr ctx 'TInt -> Expr ctx 'TInt -> Expr ctx 'TInt
  Mul :: Expr ctx 'TInt -> Expr ctx 'TInt -> Expr ctx 'TInt

  Equal :: Expr ctx 'TInt -> Expr ctx 'TInt -> Expr ctx 'TBool
  LessThan :: Expr ctx 'TInt -> Expr ctx 'TInt -> Expr ctx 'TBool

  If ::
    Expr ctx 'TBool ->
    Expr ctx t ->
    Expr ctx t ->
    Expr ctx t

  Variable :: Var ctx t -> Expr ctx t
  Lambda :: Expr (ctx ':> a) b -> Expr ctx ('TFun a b)
  Apply :: Expr ctx ('TFun a b) -> Expr ctx a -> Expr ctx b
  Fix :: Expr ctx ('TFun a a) -> Expr ctx a

--------------------------------------------------------------------------------
-- Evaluator
--------------------------------------------------------------------------------

eval :: Env ctx -> Expr ctx t -> Interpret t
eval _ (IntLit number) = number
eval _ (BoolLit boolean) = boolean
eval env (Add left right) = eval env left + eval env right
eval env (Sub left right) = eval env left - eval env right
eval env (Mul left right) = eval env left * eval env right
eval env (Equal left right) = eval env left == eval env right
eval env (LessThan left right) = eval env left < eval env right
eval env (If condition trueBranch falseBranch) =
  if eval env condition
    then eval env trueBranch
    else eval env falseBranch
eval env (Variable variable) = lookupVar variable env
eval env (Lambda body) =
  \argument -> eval (ECons argument env) body
eval env (Apply function argument) =
  eval env function (eval env argument)
eval env (Fix expression) =
  let recursiveValue = eval env expression recursiveValue
   in recursiveValue

--------------------------------------------------------------------------------
-- Programs written in the embedded language
--------------------------------------------------------------------------------

-- factorial = fix (\f -> \n ->
--   if n < 2 then 1 else n * f (n - 1))
factorial :: Expr 'Empty ('TFun 'TInt 'TInt)
factorial =
  Fix $
    Lambda $
      Lambda $
        If
          (LessThan (Variable VZ) (IntLit 2))
          (IntLit 1)
          ( Mul
              (Variable VZ)
              ( Apply
                  (Variable (VS VZ))
                  (Sub (Variable VZ) (IntLit 1))
              )
          )

-- fibonacci = fix (\fib -> \n ->
--   if n < 2 then n else fib (n - 1) + fib (n - 2))
fibonacci :: Expr 'Empty ('TFun 'TInt 'TInt)
fibonacci =
  Fix $
    Lambda $
      Lambda $
        If
          (LessThan (Variable VZ) (IntLit 2))
          (Variable VZ)
          ( Add
              ( Apply
                  (Variable (VS VZ))
                  (Sub (Variable VZ) (IntLit 1))
              )
              ( Apply
                  (Variable (VS VZ))
                  (Sub (Variable VZ) (IntLit 2))
              )
          )

-- applyTwice = \f -> \x -> f (f x)
applyTwice ::
  Expr
    'Empty
    ('TFun ('TFun 'TInt 'TInt) ('TFun 'TInt 'TInt))
applyTwice =
  Lambda $
    Lambda $
      Apply
        (Variable (VS VZ))
        (Apply (Variable (VS VZ)) (Variable VZ))

increment :: Expr 'Empty ('TFun 'TInt 'TInt)
increment =
  Lambda $
    Add (Variable VZ) (IntLit 1)

twiceIncremented :: Expr 'Empty 'TInt
twiceIncremented =
  Apply
    (Apply applyTwice increment)
    (IntLit 40)

--------------------------------------------------------------------------------
-- Entry point
--------------------------------------------------------------------------------

main :: IO ()
main = do
  let runFactorial = eval ENil factorial
      runFibonacci = eval ENil fibonacci

  putStrLn "Results from the embedded typed functional language:"
  putStrLn $ "10! = " ++ show (runFactorial 10)
  putStrLn $ "Fibonacci(20) = " ++ show (runFibonacci 20)
  putStrLn $
    "Applying increment twice to 40 = "
      ++ show (eval ENil twiceIncremented)
