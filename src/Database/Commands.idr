module Database.Commands

import Database.Types

public export
data Command 
  = Help 
  | Summary 
  | Quit
  | CreateTable String (List ColumnDef) 
  | InsertRow String (List String) 
  | ReadLast String 
  | ReadAll String 
  | FindByPk String String

public export
usageText : String
usageText = joinLines
  [ "Команды:"
  , "  help - справка."
  , "  summary - саммари по БД."
  , "  quit - выйти из REPL."
  , ""
  , "  create-table <table> <col1> <TYPE> <pk|-> <col2> <TYPE> <pk|-> ..."
  , "      Создать таблицу."
  , "      TYPE: INT | STRING"
  , "      pk  = primary_key"
  , "      -   = без атрибута"
  , "      В таблице должен быть ровно один primary_key."
  , ""
  , "  insert <table> <value1> <value2> ... - вставить запись. Значения должны идти в порядке схемы."
  , ""
  , "  last <table> - прочитать последнюю запись таблицы."
  , ""
  , "  all <table> - прочитать все записи таблицы."
  , ""
  , "  find <table> <primary_key_value> - найти запись по значению primary_key."
  , ""
  ]

parseType : String -> Either String ColumnType
parseType "INT" = Right TInt
parseType "STRING" = Right TString
parseType other = Left ("Неизвестный тип: " ++ other ++ ". Используйте INT или STRING.")

parseAttr : String -> Either String Bool
parseAttr "pk" = Right True
parseAttr "primary_key" = Right True
parseAttr "-" = Right False
parseAttr other = Left ("Неизвестный атрибут: " ++ other ++ ". Используйте pk или -.")

parseColumn : String -> String -> String -> Either String ColumnDef
parseColumn name rawType rawAttr =
  MkColumnDef <$> Right name <*> parseType rawType <*> parseAttr rawAttr

parseSchema : List String -> Either String (List ColumnDef)
parseSchema [] = Right []
parseSchema (name :: rawType :: rawAttr :: xs) =
  (::) <$> parseColumn name rawType rawAttr <*> parseSchema xs
parseSchema _ = Left "Схема таблицы должна состоять из троек: <name> <TYPE> <pk|->"

public export
parseCommand : List String -> Either String Command
parseCommand [] = Left "Пустая команда. Наберите help."
parseCommand ["help"] = Right Help
parseCommand ["summary"] = Right Summary
parseCommand ["quit"] = Right Quit
parseCommand ["last", tableName] = Right (ReadLast tableName)
parseCommand ["all", tableName] = Right (ReadAll tableName)
parseCommand ["find", tableName, keyValue] = Right (FindByPk tableName keyValue)
parseCommand ("insert" :: tableName :: values) = Right (InsertRow tableName values)
parseCommand ("create-table" :: tableName :: rest) =
  CreateTable tableName <$> parseSchema rest
parseCommand _ = Left "Неизвестная команда. Наберите help."
