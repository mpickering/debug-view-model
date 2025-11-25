{-# LANGUAGE ApplicativeDo #-}
module Examples where

import Class
import Data.List (intercalate)
import Protocol

data Timestamp = Timestamp
  { tsYear :: Int
  , tsMonth :: Int
  , tsDay :: Int
  } deriving (Eq, Show)

instance Debuggee Timestamp where
  debugValue _ref ts =
    varValue (format ts) True
  debugFields _ref (Timestamp y m d) =
    fields
      [ ("year", delegateField (NamedVar "year") y)
      , ("month", delegateField (NamedVar "month") m)
      , ("day", delegateField (NamedVar "day") d)
      ]

newtype PlainValue = PlainValue { plainToken :: String }

instance Debuggee PlainValue where
  debugValue ref (PlainValue token) =
    ifThunk ref
      (varValue "<thunk - value pending>" False)
      (varValue ("<forced " ++ token ++ ">") True)
  debugFields _ref (PlainValue token) =
    fields
      [ ("raw", delegateField (NamedVar "token") token)
      ]

data ListPreview a
  = ListNull
  | ListCons
      { lpHeadBox :: VarRef
      , lpHeadValue :: a
      , lpTailBox :: VarRef
      , lpTail :: ListPreview a
      }

instance Show a => Debuggee (ListPreview a) where
  debugValue ref preview =
    renderList [] preview
  debugFields ref preview =
    fieldsFromPreview preview

format :: Timestamp -> String
format (Timestamp y m d) =
  pad4 y ++ "-" ++ pad2 m ++ "-" ++ pad2 d
  where
    pad4 n = pad 4 n
    pad2 n = pad 2 n
    pad width n =
      let s = show n
      in replicate (max 0 (width - length s)) '0' ++ s

formatPrefix :: Show a => [a] -> Bool -> String
formatPrefix values truncated =
  "[" ++ intercalate ", " (map show values ++ suffix) ++ "]"
  where
    suffix
      | truncated = ["<tail thunk>"]
      | otherwise = []

renderList :: Show a => [a] -> ListPreview a -> Program VarValue
renderList acc ListNull =
  pure (VarValue (formatPrefix acc False) True)
renderList acc (ListCons headRef value tailRef rest) =
  branchProgram
    (toEither <$> askThunk tailRef)
    (const <$> pure (VarValue (formatPrefix (acc ++ [value]) True) True))
    (const <$> renderList (acc ++ [value]) rest)
  where
    toEither True = Left ()
    toEither False = Right ()

fieldsFromPreview :: Show a => ListPreview a -> Program VarFields
fieldsFromPreview preview =
  VarFields <$> go 1 preview
  where
    go _ ListNull = pure []
    go idx (ListCons headRef value tailRef rest) =
      (makeField (show idx) headRef value :) <$>
      branchProgram
        (toEither <$> askThunk tailRef)
        (const <$> pure [makeField "tail" tailRef rest])
        (const <$> go (idx + 1) rest)
      where
        makeField i ref v =
          ( i 
          , delegateField ref v
          )
        toEither True = Left ()
        toEither False = Right ()
