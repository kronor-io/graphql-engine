{-# LANGUAGE UndecidableInstances #-}

-- | Values that come from the metadata, such as the operands of permission
-- filters and the values of presets.
--
-- This is separate from "Hasura.RQL.IR.BoolExp", which re-exports it, so that
-- "Hasura.Function.Cache" can use it without an import cycle.
module Hasura.RQL.IR.PartialSQLExp
  ( PartialSQLExp (..),
    isStaticValue,
  )
where

import Data.Aeson
import Hasura.Authentication.Session (SessionVariable)
import Hasura.Prelude
import Hasura.RQL.Types.Backend
import Hasura.RQL.Types.BackendType

-- | Permissions get translated into boolean expressions that are threaded throuhgout the
-- parsers. For the leaf values of those permissions, we use this type, which references but doesn't
-- inline the session variables.
data PartialSQLExp (backend :: BackendType)
  = PSESessVar (SessionVarType backend) SessionVariable
  | PSESession
  | PSESQLExp (SQLExpression backend)
  deriving (Generic)

deriving instance (Backend b) => Eq (PartialSQLExp b)

deriving instance (Backend b) => Show (PartialSQLExp b)

instance
  (Backend b) =>
  NFData (PartialSQLExp b)

instance
  (Backend b) =>
  Hashable (PartialSQLExp b)

instance (Backend b) => ToJSON (PartialSQLExp b) where
  toJSON = \case
    PSESessVar colTy sessVar -> toJSON (colTy, sessVar)
    PSESession -> String "hasura_session"
    PSESQLExp e -> toJSON e

isStaticValue :: PartialSQLExp backend -> Bool
isStaticValue = \case
  PSESessVar _ _ -> False
  PSESession -> False
  PSESQLExp _ -> True
