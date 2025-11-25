{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

module Protocol
  ( VarRef(..)
  , DebugCommand(..)
  , DebugResponse(..)
  , VarValue(..)
  , VarFields(..)
  , VarFieldValue(..)
  , Box(..)
  , Program
  , branchProgram
  , askThunkProgram
  , runProgram
  ) where

-- | Identifies a variable the debugger can ask for.
data VarRef
  = NamedVar String
  | LocalVar Int
  deriving (Eq, Show)

-- | Messages the debugger can send across the boundary.
data DebugCommand
  = RequestVarValue VarRef
  | RequestVarFields VarRef
  deriving (Eq, Show)

-- | Replies from the debuggee containing a program for the debugger
-- to interpret in its environment.
data DebugResponse
  = ReplyVarValue VarRef (Program VarValue)
  | ReplyVarFields VarRef (Program VarFields)

-- | The inline representation of a variable in the debugger UI.
data VarValue = VarValue
  { varValueText :: String
  , varExpandable :: Bool
  } deriving (Eq, Show)

-- | The list of fields displayed when expanding a value.
newtype VarFields = VarFields
  { getVarFields :: [(String, VarFieldValue)] }

-- | A boxed sub-value handled by the default renderer.
data VarFieldValue
  = FieldDelegate VarRef Box

data Box where
  Box :: a -> Box

-- | The selective-style program describing how to compute values.
data Program a where
  ProgPure :: a -> Program a
  ProgAp :: Program (a -> b) -> Program a -> Program b
  ProgBranch :: Program (Either a b)
             -> Program (a -> c)
             -> Program (b -> c)
             -> Program c
  ProgEffect :: QueryOp a -> Program a

data QueryOp a where
  AskThunk :: VarRef -> (Bool -> a) -> QueryOp a

instance Functor Program where
  fmap f (ProgPure a) = ProgPure (f a)
  fmap f (ProgAp ff fx) = ProgAp (fmap (f .) ff) fx
  fmap f (ProgBranch cond left right) =
    ProgBranch
      cond
      (fmap (f .) left)
      (fmap (f .) right)
  fmap f (ProgEffect op) = ProgEffect (fmap f op)

instance Applicative Program where
  pure = ProgPure
  (<*>) = ProgAp

instance Functor QueryOp where
  fmap f (AskThunk ref k) = AskThunk ref (f . k)

branchProgram
  :: Program (Either a b)
  -> Program (a -> c)
  -> Program (b -> c)
  -> Program c
branchProgram = ProgBranch

askThunkProgram :: VarRef -> Program Bool
askThunkProgram ref = ProgEffect (AskThunk ref id)

runProgram :: (VarRef -> Bool) -> Program a -> a
runProgram env = go
  where
    go :: forall a . Program a -> a
    go (ProgPure a) = a
    go (ProgAp ff fx) = (go ff) (go fx)
    go (ProgBranch cond left right) =
      case go cond of
        Left a  -> (go left) a
        Right b -> (go right) b
    go (ProgEffect (AskThunk ref k)) =
      k (env ref)
