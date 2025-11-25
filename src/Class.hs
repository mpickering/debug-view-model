module Class
  ( Debuggee(..)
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

-- | Anything that can respond to debugger requests for either the inline
-- value or the expanded fields.
class Debuggee a where
  debugValue :: a -> VarValue
  debugFields :: a -> VarFields

varValue :: String -> Bool -> VarValue
varValue = VarValue

noFields :: VarFields
noFields = VarFields []

fields :: [(String, VarFieldValue)] -> VarFields
fields = VarFields

delegateField :: String -> a -> VarFieldValue
delegateField s b = FieldDelegate s (Box b)
