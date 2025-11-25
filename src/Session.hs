{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE GADTs #-}
module Session (runExampleSession) where

import Class
import Protocol
import Examples

runExampleSession :: IO ()
runExampleSession =
  mapM_ runExample examples
  where
    runExample Example { exampleTitle, exampleThunkEnv, exampleRef, exampleValue } = do
      putStrLn ("== " ++ exampleTitle ++ " ==")
      runFor exampleThunkEnv exampleRef exampleValue
      putStrLn ""

data Example where
  Example
    :: Debuggee a
    => { exampleTitle :: String
       , exampleThunkEnv :: VarRef -> Bool
       , exampleRef :: VarRef
       , exampleValue :: a
       }
    -> Example

examples :: [Example]
examples =
  [ Example "Timestamp sample" alwaysFalse (NamedVar "timestamp") (Timestamp 2024 8 16)
  , Example "Plain value sample" plainThunkEnv (NamedVar "plain") (PlainValue "plain-token")
  ]
  ++ listExamples
  where
    plainThunkEnv ref
      | ref == NamedVar "plain" = True
      | otherwise = False

    alwaysFalse _ = False

listExamples :: [Example]
listExamples =
  [ buildListExample "Lazy list - tail thunk after second cell"
      [1,2,3]
      [ (False, False)
      , (False, True)
      , (True, False)
      ]
  , buildListExample "Lazy list - head thunk"
      [10,20]
      [ (True, True)
      ]
  , buildListExample "Lazy list - fully forced"
      [7,8,9,10]
      (replicate 4 (False, False))
  ]

buildListExample :: Show a => String -> [a] -> [(Bool, Bool)] -> Example
buildListExample title values hints =
  Example title thunkEnv (NamedVar titleRef) preview
  where
    (preview, thunkHints) = buildListPreview values hints
    thunkEnv ref = lookupThunk ref thunkHints
    titleRef = "list." ++ map replaceSpace title

    replaceSpace c
      | c == ' ' = '-'
      | otherwise = c

runFor :: Debuggee a => (VarRef -> Bool) -> VarRef -> a -> IO ()
runFor thunkEnv ref value = do
  let valueProgram = debugValue ref value
      valueResponse = ReplyVarValue ref valueProgram
  renderResponse valueResponse
  let renderedValue = runProgram thunkEnv valueProgram
  putStrLn ("  interpreted: " ++ describeVarValue renderedValue)
  case renderedValue of
    VarValue _ True -> do
      let fieldProgram = debugFields ref value
      renderResponse (ReplyVarFields ref fieldProgram)
      let VarFields fls = runProgram thunkEnv fieldProgram
      putStrLn "  field values:"
      mapM_ (putStrLn . formatField) fls
    _ -> pure ()

renderResponse :: DebugResponse -> IO ()
renderResponse response =
  case response of
    ReplyVarValue ref program ->
      putStrLn $
        describeRef ref ++ " script sent (" ++ describeProgram program ++ ")"
    ReplyVarFields ref _ ->
      putStrLn ("Fields requested for " ++ describeRef ref)

describeVarValue :: VarValue -> String
describeVarValue (VarValue txt expand) =
  txt ++ (if expand then " (expandable)" else "")

describeProgram :: Program a -> String
describeProgram prog =
  case prog of
    _ -> "selective program"

formatField :: (String, VarFieldValue) -> String
formatField (label, fieldVal) =
  "    " ++ label ++ ": " ++ describeField fieldVal

describeField :: VarFieldValue -> String
describeField fieldVal =
  case fieldVal of
    FieldDelegate token _val -> "<delegate:" ++ describeRef token ++ ">"

describeRef :: VarRef -> String
describeRef (NamedVar name) = name
describeRef (LocalVar ix) = "#" ++ show ix

-- | Construct a 'ListPreview' value and the thunk map that indicates which
-- head and tail references are thunks.
buildListPreview :: [a] -> [(Bool, Bool)] -> (ListPreview a, [(VarRef, Bool)])
buildListPreview values statuses = go 1 values statuses
  where
    go _ [] _ = (ListNull, [])
    go idx (v:vs) sts =
      let (headThunk, tailThunk, restSts) =
            case sts of
              [] -> (False, False, [])
              ((h, t) : rest) -> (h, t, rest)
          headRef = NamedVar ("list.head" ++ show idx)
          tailRef = NamedVar ("list.tail" ++ show idx)
          (tailPreview, tailHints) = go (idx + 1) vs restSts
          preview = ListCons headRef v tailRef tailPreview
          hints = (headRef, headThunk) : (tailRef, tailThunk) : tailHints
      in (preview, hints)

lookupThunk :: VarRef -> [(VarRef, Bool)] -> Bool
lookupThunk ref hints =
  maybe False id (lookup ref hints)
