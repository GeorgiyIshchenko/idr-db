module Database.Engine

import Data.List
import Data.String
import Database.Types
import Database.Commands

import Control.Monad.State

public export
findNamed : Named a => String -> List a -> Maybe a
findNamed wanted [] = Nothing
findNamed wanted (x :: xs) =
  if nameOf x == wanted
    then Just x
    else findNamed wanted xs

public export
replaceNamed : Named a => a -> List a -> List a
replaceNamed value [] = [value]
replaceNamed value (x :: xs) =
  if nameOf value == nameOf x
    then value :: xs
    else x :: replaceNamed value xs

public export
maybeToEither : String -> Maybe a -> Either String a
maybeToEither err Nothing = Left err
maybeToEither err (Just x) = Right x

allChars : (Char -> Bool) -> List Char -> Bool
allChars p [] = True
allChars p (x :: xs) = if p x then allChars p xs else False

isIntString : String -> Bool
isIntString s =
  case unpack s of
    [] => False
    '-' :: xs => case xs of
      [] => False
      _ => allChars isDigit xs
    xs => allChars isDigit xs

parseIntValue : String -> Either String Int
parseIntValue raw =
  if isIntString raw
    then Right (cast raw)
    else Left ("Ожидался INT, но пришло: " ++ raw)

parseValue : ColumnType -> String -> Either String Value
parseValue TInt raw = VInt <$> parseIntValue raw
parseValue TString raw = Right (VString raw)

parseValues : List ColumnDef -> List String -> Either String (List Value)
parseValues [] [] = Right []
parseValues (col :: cols) (raw :: raws) =
  (::) <$> parseValue (colType col) raw <*> parseValues cols raws
parseValues [] (_ :: _) = Left "Передано слишком много значений для вставки."
parseValues (_ :: _) [] = Left "Передано слишком мало значений для вставки."

mkRowFields : List ColumnDef -> List Value -> List (String, Value)
mkRowFields [] [] = []
mkRowFields (col :: cols) (value :: values) =
  (col.colName, value) :: mkRowFields cols values
mkRowFields _ _ = []

mkRow : List ColumnDef -> List Value -> Row
mkRow cols values = MkRow (mkRowFields cols values)

assocLookup : String -> List (String, Value) -> Maybe Value
assocLookup key [] = Nothing
assocLookup key ((k, v) :: xs) =
  if key == k then Just v else assocLookup key xs

lastMaybe : List a -> Maybe a
lastMaybe [] = Nothing
lastMaybe [x] = Just x
lastMaybe (_ :: xs) = lastMaybe xs

renderRows : List Row -> String
renderRows [] = "Записей нет."
renderRows rows = joinLines (map pretty rows)

countPrimaryKeys : List ColumnDef -> Nat
countPrimaryKeys cols = foldl step 0 cols
  where
    step : Nat -> ColumnDef -> Nat
    step acc col = if isPrimary col then acc + 1 else acc

allUniqueNames : List ColumnDef -> Bool
allUniqueNames [] = True
allUniqueNames (x :: xs) =
  case findNamed (nameOf x) xs of
    Just _ => False
    Nothing => allUniqueNames xs

validateSchema : List ColumnDef -> Either String (List ColumnDef)
validateSchema [] = Left "Нельзя создать таблицу с пустой схемой."
validateSchema cols =
  case countPrimaryKeys cols of
    Z => Left "В таблице должен быть один primary_key."
    (S Z) =>
      if allUniqueNames cols
        then Right cols
        else Left "Имена колонок должны быть уникальны."
    _ => Left "В таблице может быть только один primary_key."

primaryColumn : Table -> Maybe ColumnDef
primaryColumn table = findPrimary (table.schema)
  where
    findPrimary : List ColumnDef -> Maybe ColumnDef
    findPrimary [] = Nothing
    findPrimary (col :: cols) =
      if isPrimary col then Just col else findPrimary cols

getTable : String -> Database -> Either String Table
getTable tableName (MkDatabase tabs) =
  maybeToEither ("Таблица не найдена: " ++ tableName) (findNamed tableName tabs)

saveTable : Table -> Database -> Database
saveTable table (MkDatabase tabs) = MkDatabase (replaceNamed table tabs)

createTable : Database -> String -> List ColumnDef -> Either String Database
createTable (MkDatabase tabs) tableName rawSchema = do
  schema <- validateSchema rawSchema
  case findNamed tableName tabs of
    Just _ => Left ("Таблица уже существует: " ++ tableName)
    Nothing => Right (MkDatabase (tabs ++ [MkTable tableName schema []]))

rowPrimaryValue : Table -> Row -> Maybe Value
rowPrimaryValue table row = do
  pk <- primaryColumn table
  assocLookup (colName pk) (fields row)

hasDuplicatePrimary : Table -> Row -> Bool
hasDuplicatePrimary table row =
  case rowPrimaryValue table row of
    Nothing => False
    Just newValue => anyRowHasValue newValue (table.rows)
  where
    anyRowHasValue : Value -> List Row -> Bool
    anyRowHasValue value [] = False
    anyRowHasValue value (r :: rs) =
      case rowPrimaryValue table r of
        Just existing => if existing == value then True else anyRowHasValue value rs
        Nothing => anyRowHasValue value rs

insertRow : Database -> String -> List String -> Either String Database
insertRow db tableName rawValues = do
  table <- getTable tableName db
  values <- parseValues (table.schema) rawValues
  let row = mkRow (table.schema) values
  if hasDuplicatePrimary table row
    then Left "Нарушение unique для primary_key."
    else
      let updatedTable = { rows := table.rows ++ [row] } table in
      Right (saveTable updatedTable db)

readLastRow : Database -> String -> Either String Row
readLastRow db tableName = do
  table <- getTable tableName db
  maybeToEither "В таблице пока нет записей." (lastMaybe (table.rows))

readAllRows : Database -> String -> Either String (List Row)
readAllRows db tableName = do
  table <- getTable tableName db
  Right (table.rows)

findByPrimaryKey : Database -> String -> String -> Either String Row
findByPrimaryKey db tableName rawKey = do
  table <- getTable tableName db
  pk <- maybeToEither "У таблицы не найден primary_key." (primaryColumn table)
  wanted <- parseValue (colType pk) rawKey
  maybeToEither "Запись с таким primary_key не найдена." (findRow wanted table (table.rows))
  where
    findRow : Value -> Table -> List Row -> Maybe Row
    findRow wanted table [] = Nothing
    findRow wanted table (row :: rs) =
      case rowPrimaryValue table row of
        Just current => if current == wanted then Just row else findRow wanted table rs
        Nothing => findRow wanted table rs

summaryText : Database -> String
summaryText (MkDatabase tabs) =
  joinLines
    ( [ "Сводка по базе данных:"
      , "Таблиц: " ++ show (length tabs)
      , "Всего записей: " ++ show (foldl countRows 0 tabs)
      ]
      ++ map tableLine tabs
    )
  where
    countRows : Nat -> Table -> Nat
    countRows acc table = acc + length (table.rows)

    tableLine : Table -> String
    tableLine table =
      "- " ++ tableName table ++
      " | колонок: " ++ show (length (table.schema)) ++
      " | записей: " ++ show (length (table.rows))

AppM : Type -> Type
AppM a = StateT AppState (Either String) a

liftEither : Either String a -> AppM a
liftEither (Left err) = ST (\y => Left err)
liftEither (Right value) = pure value

setOutput : String -> AppM ()
setOutput str = modify (\x => {output := str} x)

setDbAndOutput : Database -> String -> AppM ()
setDbAndOutput newDb text =
  modify (\st => { db := newDb, output := text } st)

execute : Command -> AppM ReplAction

execute Quit = do
  pure Finish

execute Help = do
  setOutput usageText
  pure KeepRunning

execute Summary = do
  curDb <- gets db
  setOutput (summaryText curDb)
  pure KeepRunning

execute (CreateTable tableName schema) = do
  curDb <- gets db
  newDb <- liftEither (createTable curDb tableName schema)
  setDbAndOutput newDb ("Таблица " ++ tableName ++ " успешно создана.")
  pure KeepRunning

execute (InsertRow tableName values) = do
  curDb <- gets db
  newDb <- liftEither (insertRow curDb tableName values)
  setDbAndOutput newDb ("Запись добавлена в таблицу " ++ tableName ++ ".")
  pure KeepRunning

execute (ReadLast tableName) = do
  curDb <- gets db
  row <- liftEither (readLastRow curDb tableName)
  setOutput (pretty row)
  pure KeepRunning

execute (ReadAll tableName) = do
  curDb <- gets db
  rows <- liftEither (readAllRows curDb tableName)
  setOutput (renderRows rows)
  pure KeepRunning

execute (FindByPk tableName keyValue) = do
  curDb <- gets db
  row <- liftEither (findByPrimaryKey curDb tableName keyValue)
  setOutput (pretty row)
  pure KeepRunning

runInputM : List String -> AppM ReplAction
runInputM tokens = do
  cmd <- liftEither (parseCommand tokens)
  execute cmd

public export
runInput : AppState -> List String -> Either String (EvalResult AppState)
runInput st tokens =
  case runStateT st (runInputM tokens) of
    Left err => Left err

    Right (newSt, KeepRunning) =>
      Right (Continue newSt)

    Right (newSt, Finish) =>
      Right Stop
