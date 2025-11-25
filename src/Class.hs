module Class
  ( Debuggee(..)
  , VarRef(..)
  , VarValue(..)
  , VarFields(..)
  , VarFieldValue(..)
  , Program
  , varValue
  , noFields
  , fields
  , delegateField
  , askThunk
  , ifThunk
  ) where

import Protocol

-- | Anything that can respond to debugger requests for either the inline
-- value or the expanded fields. Each response is expressed as a 'Program'
-- so the debugger can evaluate it with additional information (like thunk
-- status) supplied later.
class Debuggee a where
  debugValue :: VarRef -> a -> Program VarValue
  debugFields :: VarRef -> a -> Program VarFields

varValue :: String -> Bool -> Program VarValue
varValue text expand = pure (VarValue text expand)

noFields :: Program VarFields
noFields = pure (VarFields [])

fields :: [(String, VarFieldValue)] -> Program VarFields
fields = pure . VarFields

delegateField :: VarRef -> a -> VarFieldValue
delegateField label value = FieldDelegate label (Box value)

askThunk :: VarRef -> Program Bool
askThunk = askThunkProgram

ifThunk :: VarRef -> Program b -> Program b -> Program b
ifThunk ref onThunk onForced =
  branchProgram
    (toEither <$> askThunk ref)
    (const <$> onThunk)
    (const <$> onForced)
  where
    toEither True = Left ()
    toEither False = Right ()
