module Hasura.RQL.PermissionSpec (spec) where

import Control.Monad.Writer.Strict (runWriter)
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as Set
import Data.Sequence qualified as Seq
import Hasura.Authentication.Role (ParentRoles (..), Role (..), RoleName, mkRoleName)
import Hasura.Backends.Postgres.Instances.Types ()
import Hasura.Backends.Postgres.SQL.DML (SQLExp (SELit))
import Hasura.Backends.Postgres.SQL.Types (FunctionName (..), QualifiedObject (..), publicSchema)
import Hasura.Function.Cache (FunctionAccess (..))
import Hasura.Prelude
import Hasura.RQL.DDL.Schema.Cache
import Hasura.RQL.DDL.Schema.Cache.Permission
import Hasura.RQL.IR.BoolExp (PartialSQLExp (PSESQLExp))
import Hasura.RQL.Types.Action
import Hasura.RQL.Types.BackendType (BackendType (Postgres), PostgresKind (Vanilla))
import Hasura.RQL.Types.Common (defaultSource)
import Test.Hspec

spec :: Spec
spec = do
  booleanPermissionSpec
  functionPermissionSpec

mkRoleNameE :: Text -> RoleName
mkRoleNameE = fromMaybe (error "rolename error") . mkRoleName

orderRolesE :: [Role] -> OrderedRoles
orderRolesE = either (error "orderRoles error") id . runExcept . orderRoles

-- | spec to test permissions inheritance for boolean permissions (action permissions)
booleanPermissionSpec :: Spec
booleanPermissionSpec = do
  let role1Name = mkRoleNameE "role1"
      role2Name = mkRoleNameE "role2"
      role3Name = mkRoleNameE "role3"
      inheritedRole1Name = mkRoleNameE "inheritedRole1"
      inheritedRole2Name = mkRoleNameE "inheritedRole2"
      inheritedRole3Name = mkRoleNameE "inheritedRole3"
      role1 = Role role1Name $ ParentRoles mempty
      role2 = Role role2Name $ ParentRoles mempty
      role3 = Role role3Name $ ParentRoles mempty
      inheritedRole1 = Role inheritedRole1Name $ ParentRoles $ Set.fromList [role1Name, role2Name]
      inheritedRole2 = Role inheritedRole2Name $ ParentRoles $ Set.fromList [role3Name, inheritedRole1Name]
      inheritedRole3 = Role inheritedRole3Name $ ParentRoles $ Set.fromList [role1Name, role2Name]
      orderedRoles = orderRolesE [role1, role2, role3, inheritedRole1, inheritedRole2, inheritedRole3]
      metadataPermissions =
        HashMap.fromList $ [(role3Name, ActionPermissionInfo role3Name), (inheritedRole1Name, ActionPermissionInfo inheritedRole1Name)]
      processedPermissions = mkBooleanPermissionMap ActionPermissionInfo metadataPermissions orderedRoles
  describe "Action Permissions" $ do
    it "overrides the inherited permission for a role if permission already exists in the metadata"
      $ HashMap.lookup inheritedRole1Name processedPermissions
      `shouldBe` (Just (ActionPermissionInfo inheritedRole1Name))
    it "when a role doesn't have a metadata permission and at least one of its parents has, then the inherited role should inherit the permission"
      $ HashMap.lookup inheritedRole2Name processedPermissions
      `shouldBe` (Just (ActionPermissionInfo inheritedRole2Name))
    it "when a role doesn't have a metadata permission and none of the parents have permissions, then the inherited role should not inherit the permission"
      $ HashMap.lookup inheritedRole3Name processedPermissions
      `shouldBe` Nothing

-- | See Note [Function argument presets]
functionPermissionSpec :: Spec
functionPermissionSpec = describe "Function Permissions" do
  it "inherits presets when all parents with a permission agree" do
    inherit [(role1, presets "1"), (role2, presets "1")]
      `shouldBe` (Just (presets "1"), Just (presets "1"), 0)
  it "ignores parents without a permission" do
    inherit [(role1, presets "1")]
      `shouldBe` (Just (presets "1"), Just (presets "1"), 0)
  it "denies access, also to nested roles, when presets are different" do
    inherit [(role1, presets "1"), (role2, presets "2")]
      `shouldBe` (Just FAConflictingPresets, Just FAConflictingPresets, 2)
  it "denies access when only some parents have presets" do
    inherit [(role1, presets "1"), (role2, FAAllowed mempty)]
      `shouldBe` (Just FAConflictingPresets, Just FAConflictingPresets, 2)
  it "prefers explicit permissions" do
    inherit [(role1, presets "1"), (role2, presets "2"), (inherited, presets "3")]
      `shouldBe` (Just (presets "3"), Just (presets "3"), 0)
  it "doesn't add permissions when no parent has one" do
    inherit [] `shouldBe` (Nothing, Nothing, 0)
  where
    role1 = mkRoleNameE "role1"
    role2 = mkRoleNameE "role2"
    inherited = mkRoleNameE "inherited"
    nested = mkRoleNameE "nested"

    presets :: Text -> FunctionAccess ('Postgres 'Vanilla)
    presets value = FAAllowed $ HashMap.singleton "tenant_id" $ PSESQLExp $ SELit value

    orderedRoles =
      orderRolesE
        [ Role role1 $ ParentRoles mempty,
          Role role2 $ ParentRoles mempty,
          Role inherited $ ParentRoles $ Set.fromList [role1, role2],
          Role nested $ ParentRoles $ Set.fromList [inherited]
        ]

    -- the access of both inherited roles, and the number of inconsistencies
    inherit ::
      [(RoleName, FunctionAccess ('Postgres 'Vanilla))] ->
      (Maybe (FunctionAccess ('Postgres 'Vanilla)), Maybe (FunctionAccess ('Postgres 'Vanilla)), Int)
    inherit permissions =
      let (result, inconsistencies) =
            runWriter
              $ inheritFunctionPermissions defaultSource (QualifiedObject publicSchema (FunctionName "f")) orderedRoles
              $ HashMap.fromList permissions
       in (HashMap.lookup inherited result, HashMap.lookup nested result, Seq.length inconsistencies)
