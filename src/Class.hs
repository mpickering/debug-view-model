module Class
  ( DebugContext(..)
  , Debuggee(..)
  , VarRef(..)
  , VarValue(..)
  , VarFields(..)
  , VarFieldValue(..)
  , varValue
  , noFields
  , fields
  , delegateField
  ) where

import Protocol 

-- | Passed to the debuggee every time the debugger inspects a value.
data DebugContext = DebugContext
  { dcFrame :: String
  , dcPath :: [String]
  } deriving (Eq, Show)

-- | Anything that can respond to debugger requests for either the inline
-- value or the expanded fields.
class Debuggee a where
  debugValue :: DebugContext -> VarRef -> a -> VarValue
  debugFields :: DebugContext -> VarRef -> a -> VarFields

varValue :: String -> Bool -> VarValue
varValue = VarValue

noFields :: VarFields
noFields = VarFields []

fields :: [(String, VarFieldValue)] -> VarFields
fields = VarFields

delegateField :: String -> a -> VarFieldValue
delegateField s b = FieldDelegate s (Box b)
