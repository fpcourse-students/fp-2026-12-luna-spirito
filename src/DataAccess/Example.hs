{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}

module DataAccess.Example where

import Control.Monad.IO.Class
import Data.Int
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as T
import DataAccess.Prelude ((.==))
import DataAccess.Prelude qualified as DA
import GHC.Generics
import MetaUtils (todo)

data User = User
  { userId :: !Int64
  , userName :: !Text
  }
  deriving stock (Show, Eq)
  deriving stock Generic -- Генерируем мета-информацию для структуры.
  deriving anyclass DA.ToRow -- Даём библиотеке сгенерировать инстанс по Generic.
  deriving anyclass DA.FromRow

instance DA.ToSchema User where
  schema = DA.table "users" $
       DA.column "id" DA.serial
    <> DA.column "name" (DA.unique DA.text)

data Interest = Interest
  { interestUser :: !Int64
  , interestValue :: !Text
  }
  deriving stock (Show, Eq)
  deriving stock Generic
  deriving anyclass DA.ToRow
  deriving anyclass DA.FromRow

instance DA.ToSchema Interest where
  schema = DA.table "interests" $
       DA.column "user" (DA.pk DA.integer)
    <> DA.column "value" DA.text

exampleMain :: IO ()
exampleMain = DA.runSqlAction ":memory:" do
  DA.create (DA.schema :: DA.Schema User)
  DA.create (DA.schema :: DA.Schema Interest)
  n <- DA.insert User { userId = DA.auto, userName = "Andrey" }
  m <- DA.insert User { userId = DA.auto, userName = "Ilya" }
  _ <- DA.insert Interest { interestUser = n, interestValue = "Вышивание"}
  DA.drop (DA.schema @Interest)
  liftIO $ T.putStrLn $ "Last added ids: " <> Text.pack (show n) <> ", " <> Text.pack (show m)
  user :: User <- DA.findOne ["id" .== n]
  liftIO $ print user

registerUser :: Text -> DA.SqlAction User
registerUser name = do
  n <- DA.insert User { userId = DA.auto, userName = name }
  DA.findOne ["id" .== n]
