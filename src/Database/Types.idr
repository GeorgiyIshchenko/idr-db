module Database.Types

import Data.List
import Data.String

{- Beautiful output -}
public export
interface Pretty a where
  pretty : a -> String

{- Named object for table -}
public export
interface Named a where
  nameOf : a -> String

{- Join str helper -}
public export
joinWith : String -> List String -> String
joinWith sep [] = ""
joinWith sep [x] = x
joinWith sep (x :: xs) = x ++ sep ++ joinWith sep xs

{- Join line break helper -}
public export
joinLines : List String -> String
joinLines = joinWith "\n"

{- Supported column types -}
public export
data ColumnType = TInt | TString

{- Pretty realization for column types -}
Pretty ColumnType where
  pretty TInt = "INT"
  pretty TString = "STRING"

{- Show realization -}
Show ColumnType where
  show = pretty

public export
Eq ColumnType where
  TInt == TInt = True
  TString == TString = True
  _ == _ = False

public export
data Value = VInt Int | VString String

Pretty Value where
  pretty (VInt x) = show x
  pretty (VString s) = s

Show Value where
  show = pretty

public export
Eq Value where
  (VInt a) == (VInt b) = a == b
  (VString a) == (VString b) = a == b
  _ == _ = False

public export
record ColumnDef where
  constructor MkColumnDef
  colName : String
  colType : ColumnType
  isPrimary : Bool

public export
Named ColumnDef where
  nameOf = colName

Pretty ColumnDef where
  pretty col =
    col.colName ++ " : " ++ pretty (colType col) ++
      (if isPrimary col then " [primary_key]" else "")

Show ColumnDef where
  show = pretty

public export
record Row where
  constructor MkRow
  fields : List (String, Value)

public export
Pretty Row where
  pretty (MkRow fs) =
    "{ " ++ joinWith ", " (map renderField fs) ++ " }"
    where
      renderField : (String, Value) -> String
      renderField (name, value) = name ++ " = " ++ pretty value

public export
Show Row where
  show = pretty

public export
record Table where
  constructor MkTable
  tableName : String
  schema : List ColumnDef
  rows : List Row

public export
Named Table where
  nameOf = tableName

public export
Pretty Table where
  pretty table =
    "table " ++ tableName table ++ " (" ++ joinWith ", " (map pretty (table.schema)) ++ ")"

public export
Show Table where
  show = pretty

public export
record Database where
  constructor MkDatabase
  tables : List Table

public export
Pretty Database where
  pretty (MkDatabase tabs) = "tables: " ++ show (length tabs)

public export
Show Database where
  show = pretty

{- REPL state -}
public export
record AppState where
  constructor MkAppState
  db : Database
  output : String

public export
Show AppState where
  show st = st.output

public export
data EvalResult st = Continue st | Stop

public export
data ReplAction = KeepRunning | Finish

public export
emptyDatabase : Database
emptyDatabase = MkDatabase []

public export
initialState : AppState
initialState = MkAppState emptyDatabase "База данных пуста. Наберите help, чтобы посмотреть команды."
