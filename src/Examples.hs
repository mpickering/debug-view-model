module Examples where

import Class

data Timestamp = Timestamp
  { tsYear :: Int
  , tsMonth :: Int
  , tsDay :: Int
  } deriving (Eq, Show)

instance Debuggee Timestamp where
  debugValue _ctx _var ts =
    varValue (format ts) True
  debugFields _ctx _var (Timestamp y m d) =
    fields
      [ ("year", delegateField "y" y)
      , ("month", delegateField "m" m)
      , ("day", delegateField "d" d)
      ]

newtype PlainValue = PlainValue { plainToken :: String }

instance Debuggee PlainValue where
  debugValue _ctx _var (PlainValue token) =
    varValue ("<custom summary for " ++ token ++ ">") True
  debugFields _ctx _var (PlainValue token) =
    fields
      [ ("raw", delegateField "token" token)
      ]

format :: Timestamp -> String
format (Timestamp y m d) =
  pad4 y ++ "-" ++ pad2 m ++ "-" ++ pad2 d
  where
    pad4 n = pad 4 n
    pad2 n = pad 2 n
    pad width n =
      let s = show n
      in replicate (max 0 (width - length s)) '0' ++ s
