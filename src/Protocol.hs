{-# LANGUAGE GADTs #-}
module Protocol where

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

-- | Replies from the debuggee. The debugger knows whether it asked for
-- a value or a set of fields.
data DebugResponse
  = ReplyVarValue VarRef VarValue
  | ReplyVarFields VarRef VarFields

-- | The inline representation of a variable in the debugger UI.
data VarValue = VarValue
  { varValueText :: String
  , varExpandable :: Bool
}

-- | The list of fields displayed when expanding a value.
newtype VarFields = VarFields
  { getVarFields :: [(String, VarFieldValue)] }

-- | How to render a field. Either directly provide text or delegate to
-- the default renderer identified by a token.
data VarFieldValue
  = FieldDelegate String Box


data Box where 
   Box :: a -> Box
