module Session (runExampleSession) where

import Class
import Protocol
import Examples

runExampleSession :: IO ()
runExampleSession = do
  putStrLn "== Timestamp sample =="
  runFor timestampRef timestampValue
  putStrLn ""
  putStrLn "== Delegated sample =="
  runFor plainRef plainValue
  where
    context = DebugContext { dcFrame = "main", dcPath = ["watch"] }
    timestampRef = NamedVar "timestamp"
    plainRef = NamedVar "plain"
    timestampValue = Timestamp 2024 8 16
    plainValue = PlainValue "plain-token"

    runFor ref value = do
      let valueRes = ReplyVarValue ref (debugValue context ref value)
      renderResponse valueRes
      case valueRes of
        ReplyVarValue _ varVal
          | varExpandable varVal -> do
              let fieldsRes = ReplyVarFields ref (debugFields context ref value)
              renderResponse fieldsRes
          | otherwise -> pure ()
        _ -> pure ()

renderResponse :: DebugResponse -> IO ()
renderResponse response =
  case response of
    ReplyVarValue ref val ->
      putStrLn $
        describeRef ref ++ " = " ++ varValueText val ++ expandableSuffix val
    ReplyVarFields ref (VarFields fls) -> do
      putStrLn ("Fields for " ++ describeRef ref ++ ":")
      mapM_ (putStrLn . formatField) fls
  where
    expandableSuffix v
      | varExpandable v = " (expandable)"
      | otherwise = ""

    formatField (label, fieldVal) =
      "  " ++ label ++ ": " ++ describeField fieldVal

describeField :: VarFieldValue -> String
describeField fieldVal =
  case fieldVal of
    FieldDelegate token _ -> "<delegate:" ++ token ++ ">"

describeRef :: VarRef -> String
describeRef (NamedVar name) = name
describeRef (LocalVar ix) = "#" ++ show ix
