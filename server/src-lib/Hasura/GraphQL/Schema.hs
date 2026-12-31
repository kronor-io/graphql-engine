{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Hasura.GraphQL.Schema
  ( buildGQLContext,
  )
where

import Control.Concurrent.Extended (concurrentlyEIO, forBoundedConcurrentlyEIO, getNumCapabilities)
import Control.Concurrent.STM qualified as STM
import Control.Exception (evaluate)
import Control.Lens hiding (contexts)
import Control.Monad.Memoize
import Data.Either (fromRight)
import Data.HashMap.Strict qualified as HashMap
import Data.HashMap.Strict.InsOrd qualified as InsOrdHashMap
import Data.HashSet qualified as Set
import Data.List.Extended (duplicates)
import Data.Text.Extended
import Data.Text.NonEmpty qualified as NT
import Database.PG.Query.Pool qualified as PG
import Hasura.Authentication.Role (ParentRoles (..), Role (..), RoleName, adminRoleName, mkRoleNameSafe, roleNameToTxt)
import Hasura.Base.Error
import Hasura.Base.ErrorMessage
import Hasura.Base.ToErrorValue
import Hasura.EncJSON
import Hasura.Function.Cache
import Hasura.GraphQL.ApolloFederation
import Hasura.GraphQL.Context
import Hasura.GraphQL.Namespace
import Hasura.GraphQL.Parser.Schema.Convert (convertToSchemaIntrospection)
import Hasura.GraphQL.Schema.Backend
import Hasura.GraphQL.Schema.Common
import Hasura.GraphQL.Schema.Instances ()
import Hasura.GraphQL.Schema.Introspect
import Hasura.GraphQL.Schema.Parser
  ( FieldParser,
    Kind (..),
    Parser,
    Schema,
  )
import Hasura.GraphQL.Schema.Parser qualified as P
import Hasura.GraphQL.Schema.Postgres
import Hasura.GraphQL.Schema.Relay
import Hasura.GraphQL.Schema.Remote (buildRemoteParser)
import Hasura.GraphQL.Schema.RemoteRelationship
import Hasura.GraphQL.Schema.Table
import Hasura.GraphQL.Schema.Typename (MkTypename (..))
import Hasura.Logging
import Hasura.LogicalModel.Cache (_lmiPermissions)
import Hasura.Name qualified as Name
import Hasura.NativeQuery.Cache (NativeQueryCache, _nqiReturns)
import Hasura.Prelude
import Hasura.QueryTags.Types
import Hasura.RQL.DDL.SchemaRegistry
import Hasura.RQL.IR
import Hasura.RQL.Types.Action
import Hasura.RQL.Types.Backend
import Hasura.RQL.Types.BackendTag (HasTag)
import Hasura.RQL.Types.Column
import Hasura.RQL.Types.Common
import Hasura.RQL.Types.ComputedField
import Hasura.RQL.Types.CustomTypes
import Hasura.RQL.Types.Metadata.Object
import Hasura.RQL.Types.Permission
import Hasura.RQL.Types.Relationships.Remote
import Hasura.RQL.Types.Schema.Options (SchemaOptions (..))
import Hasura.RQL.Types.Schema.Options qualified as Options
import Hasura.RQL.Types.SchemaCache hiding (askTableInfo)
import Hasura.RQL.Types.Source
import Hasura.RQL.Types.SourceCustomization as SC
import Hasura.RemoteSchema.Metadata
import Hasura.RemoteSchema.SchemaCache
import Hasura.SQL.AnyBackend qualified as AB
import Hasura.Server.Init.Config (RelayModeStatus (..), isRelayEnabled)
import Hasura.Server.Init.Logging
import Hasura.Server.Types
import Hasura.StoredProcedure.Cache (StoredProcedureCache, _spiReturns)
import Hasura.Table.Cache
import Language.GraphQL.Draft.Syntax qualified as G
import Data.Typeable (Typeable, cast)
import Hasura.RQL.Types.BackendType (BackendType (Postgres), PostgresKind (Vanilla))
import Hasura.RQL.Types.Relationships.Local (RelTarget (..), riTarget)
import System.IO (fixIO)
import System.IO.Unsafe (unsafeInterleaveIO)

-------------------------------------------------------------------------------

-- | An alias for the `Context` information that is stored per role and the admin
--    introspection that is stored in the schema cache.
type RoleContextValue = (RoleContext GQLContext, HashSet InconsistentMetadata, G.SchemaIntrospection)

-- Building contexts

-- | Builds the full GraphQL context for a given query type.
--
-- A 'GQLContext' stores how an incoming request should be processed: how to
-- translate each incoming field of a request into a corresponding semantic
-- representation. There is a different one per 'Role', as each role might have
-- different permissions, and therefore not access to the same set of objects in
-- the schema.
--
-- This function takes all necessary information from the metadata, and the
-- 'GraphQLQueryType', and builds all relevant contexts: a hash map from
-- 'RoleName' to their 'GQLContext' and the "default" context for
-- unauthenticated users.
--
-- When building the schema for each role, we treat the remote schemas as
-- "second-class citizens" compared to sources; more specifically, we attempt to
-- detect whether the inclusion of a given remote schema would result in root
-- fields conflict, and only keep schemas that don't generate any. This results
-- in a partial schema being available to the users, and a better error message
-- than would arise from 'safeSelectionSet'.
buildGQLContext ::
  forall m.
  ( MonadError QErr m,
    MonadIO m
  ) =>
  Options.InferFunctionPermissions ->
  Options.RemoteSchemaPermissions ->
  HashSet ExperimentalFeature ->
  SQLGenCtx ->
  ApolloFederationStatus ->
  RelayModeStatus ->
  SourceCache ->
  HashMap RemoteSchemaName (RemoteSchemaCtx, MetadataObject) ->
  ActionCache ->
  AnnotatedCustomTypes ->
  HashMap RoleName Role ->
  Maybe SchemaRegistryContext ->
  Logger Hasura ->
  m
    ( -- Hasura schema
      ( G.SchemaIntrospection,
        HashMap RoleName (RoleContext GQLContext),
        GQLContext,
        HashSet InconsistentMetadata
      ),
      -- Relay schema
      ( HashMap RoleName (RoleContext GQLContext),
        GQLContext
      ),
      SchemaRegistryAction
    )
buildGQLContext
  functionPermissions
  remoteSchemaPermissions
  experimentalFeatures
  sqlGen
  apolloFederationStatus
  relayMode
  sources
  allRemoteSchemas
  allActions
  customTypes
  roles
  mSchemaRegistryContext
  logger = do
    let remoteSchemasRoles = concatMap (HashMap.keys . _rscPermissions . fst . snd) $ HashMap.toList allRemoteSchemas
        actionRoles =
          Set.insert adminRoleName
            $ Set.fromList (allActionInfos ^.. folded . aiPermissions . to HashMap.keys . folded)
            <> Set.fromList (bool mempty remoteSchemasRoles $ remoteSchemaPermissions == Options.EnableRemoteSchemaPermissions)
        allActionInfos = HashMap.elems allActions
        allTableRoles = Set.fromList $ getTableRoles =<< HashMap.elems sources
        allLogicalModelRoles = Set.fromList $ getLogicalModelRoles =<< HashMap.elems sources
        allRoles = actionRoles <> allTableRoles <> allLogicalModelRoles

    -- With Relay enabled, build role contexts in parallel, with one role per
    -- capability at a time. We'd prefer deterministic parallelism but that isn't
    -- really acheivable (see mono #3829). NOTE: the admin role will still be a
    -- bottleneck here, even on huge_schema which has many roles.
    --
    -- With Relay disabled, we deliberately build one role at a time instead, to
    -- bound the memory held at the peak of a rebuild: see Note [Building role
    -- parsers lazily].
    capabilities <- liftIO getNumCapabilities
    -- See Note [Sharing comparison expressions between roles] in
    -- Hasura.GraphQL.Schema.BoolExp
    sharedComparisons <-
      liftIO
        $ buildSharedComparisons
          (buildSchemaOptions (sqlGen, functionPermissions) experimentalFeatures)
          sources
    let buildHasuraRoleContext checks role =
          buildRoleContext
            checks
            sharedComparisons
            (sqlGen, functionPermissions)
            sources
            allRemoteSchemas
            allActionInfos
            customTypes
            role
            remoteSchemaPermissions
            experimentalFeatures
            apolloFederationStatus
            mSchemaRegistryContext
    (hasuraContexts, relayContexts) <-
      if isRelayEnabled relayMode
        then do
          contexts <-
            fmap HashMap.fromList
              $ forBoundedConcurrentlyEIO capabilities (Set.toList allRoles)
              $ \role ->
                (role,)
                  <$> concurrentlyEIO
                    (buildHasuraRoleContext CheckSchema role)
                    ( buildRelayRoleContext
                        (sqlGen, functionPermissions)
                        sources
                        allActionInfos
                        customTypes
                        role
                        experimentalFeatures
                    )
          pure (fst <$> contexts, snd <$> contexts)
        else do
          -- The rebuilds of the roles' contexts, each on its role's first
          -- request, see Note [Sharing parsers with an inherited role].
          let sharing = HashMap.fromList [(role, shared) | role <- Set.toList allRoles, Just shared <- [inheritedRoleSharing roles sources role]]
              sharedTablesByParent = HashMap.fromListWith (<>) (HashMap.elems sharing)
              keptParsers role parsers = case HashMap.lookup role sharedTablesByParent of
                Just sharedTables -> restrictMemoizedParsers (isSharedTableKey sharedTables) parsers
                Nothing -> noMemoizedParsers
          rebuilds <- liftIO $ fixIO \rebuildsByRole ->
            fmap HashMap.fromList $ for (Set.toList allRoles) \role -> do
              rebuild <- unsafeInterleaveIO $ runExceptT do
                let initialParsers = case HashMap.lookup role sharing of
                      Just (parent, sharedTables)
                        | Just (Deferred parentRebuild) <- HashMap.lookup parent rebuildsByRole,
                          Right (_, parentParsers) <- parentRebuild ->
                            restrictMemoizedParsers (isSharedTableKey sharedTables) parentParsers
                      _ -> noMemoizedParsers
                (context, parsers) <-
                  buildRoleContextFrom
                    initialParsers
                    SkipSchemaChecks
                    sharedComparisons
                    (sqlGen, functionPermissions)
                    sources
                    allRemoteSchemas
                    allActionInfos
                    customTypes
                    role
                    remoteSchemaPermissions
                    experimentalFeatures
                    apolloFederationStatus
                    mSchemaRegistryContext
                -- Evaluated: a thunk would keep all of the role's memoized
                -- parsers alive.
                let !kept = keptParsers role parsers
                pure (context, kept)
              pure (role, Deferred rebuild)
          -- One role at a time, see Note [Building role parsers lazily]
          hctxs <-
            fmap HashMap.fromList
              $ for (Set.toList allRoles)
              $ \role ->
                (role,)
                  <$> buildRoleContextLazily
                    role
                    (buildHasuraRoleContext CheckSchema role)
                    ( case HashMap.lookup role rebuilds of
                        Just (Deferred rebuild) -> liftEither $ fst <$> rebuild
                        Nothing -> buildHasuraRoleContext SkipSchemaChecks role
                    )
          pure (hctxs, HashMap.empty)

    adminIntrospection <-
      case HashMap.lookup adminRoleName hasuraContexts of
        Just (_context, _errors, introspection) -> pure introspection
        Nothing -> throw500 "buildGQLContext failed to build for the admin role"
    (unauthenticated, unauthenticatedRemotesErrors) <- unauthenticatedContext (sqlGen, functionPermissions) sources allRemoteSchemas experimentalFeatures remoteSchemaPermissions

    writeToSchemaRegistryAction <-
      forM mSchemaRegistryContext $ \schemaRegistryCtx -> do
        -- NOTE!: Where this code path is reached it's absolutely crucial that
        -- we have a thread reading, otherwise we have an unbounded space leak
        res <- liftIO $ runExceptT $ PG.runTx' (_srpaMetadataDbPoolRef schemaRegistryCtx) selectNowQuery
        case res of
          Left err ->
            pure $ \_ _ _ ->
              unLogger logger $ mkGenericLog @Text LevelWarn "schema-registry" ("Failed to fetch the time from metadata db correctly: " <> showQErr err)
          Right now -> do
            let schemaRegistryMap = generateSchemaRegistryMap hasuraContexts
                projectSchemaInfo = \metadataResourceVersion inconsistentMetadata metadata ->
                  ProjectGQLSchemaInformation
                    schemaRegistryMap
                    (IsMetadataInconsistent $ checkMdErrs inconsistentMetadata)
                    (calculateSchemaSDLHash (generateSDL adminIntrospection) adminRoleName)
                    metadataResourceVersion
                    now
                    metadata
            pure
              $ \metadataResourceVersion inconsistentMetadata metadata ->
                STM.atomically
                  $ STM.writeTQueue (_srpaSchemaRegistryTQueueRef schemaRegistryCtx)
                  -- NOTE!: this is a rare case where we'd like this to be a thunk
                  -- because it is significant work we can avoid entirely in
                  -- EE, where this queue is just drained and items discarded
                  $ projectSchemaInfo metadataResourceVersion inconsistentMetadata metadata

    pure
      ( ( adminIntrospection,
          HashMap.map (view _1) hasuraContexts,
          unauthenticated,
          Set.unions $ unauthenticatedRemotesErrors : (view _2 <$> HashMap.elems hasuraContexts)
        ),
        ( relayContexts,
          -- Currently, remote schemas are exposed through Relay, but ONLY through
          -- the unauthenticated role.  This is probably an oversight.  See
          -- hasura/graphql-engine-mono#3883.
          unauthenticated
        ),
        writeToSchemaRegistryAction
      )
    where
      checkMdErrs = not . null

      generateSchemaRegistryMap :: HashMap RoleName RoleContextValue -> SchemaRegistryMap
      generateSchemaRegistryMap mpr =
        flip HashMap.mapWithKey mpr $ \r (_, _, schemaIntrospection) ->
          let schemaSdl = generateSDL schemaIntrospection
           in (GQLSchemaInformation (SchemaSDL schemaSdl) (calculateSchemaSDLHash schemaSdl r))

{- Note [Building role parsers lazily]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The roles' parsers are most of the schema cache, and while a new schema cache
is built the old one stays live to serve requests, so building every role's
parsers up front holds two full sets of parsers at the peak of a rebuild. What
the schema cache needs right away is much smaller: the inconsistencies found
while building each role, its root field names, which optional parsers exist,
and the admin role's introspection (to validate query collections and REST
endpoints, and for OpenAPI and the schema registry).

So we build each role's context on its own, one role at a time, keep only
those, and let its parsers become garbage before the next role is built. In
their place we store a context whose parsers rebuild the real one on the
role's first GraphQL request and keep it from then on. During a rebuild the new
schema cache holds at most one role's parsers, and after the swap the heap holds
the parsers of the roles that have been used since.

The other roles' introspection is only read by the schema registry; it is a
thunk that rebuilds the role's context.

The rebuild skips the checks for conflicting type definitions: it builds the
same schema from the same schema cache as the eager build, which passed them.
'buildRoleContext' is a function of its arguments (its only effects are the
memoization's IORefs and the shared comparison expressions, which are built
from the same inputs), both builds get the same arguments, and the checks are
a function of the schema they build; so the rebuild would pass them too. As a
guard against that ever changing, the rebuild is checked to have the eager
build's root fields, and fails with an internal error if it doesn't.
The checks walk every type of the schema. That evaluates every type definition
and parser that the role's requests never reach (see Note [Data-driven table
input objects] in Hasura.GraphQL.Schema.TableFields), and keeps them alive with the
role's parsers: for Kronor's metadata, about 4 MiB of live heap across the
roles used in production. Unless a schema registry needs it, the rebuild's
introspection is left empty.

Nothing may hold on to the eager context, which is why the stand-in is built
by matching on the optional parsers rather than by mapping over them, and
evaluated in IO before it is returned.

This only applies when the Relay API is disabled: with Relay enabled, every
role's Hasura and Relay contexts are built together and keep their parsers.
-}

{- Note [Sharing parsers with an inherited role]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An inherited role with a single parent has, on most tables, exactly its
parent's permissions: inherited roles are often a parent role plus a few
extra tables or columns. On those tables both roles build the same parsers, so
once the parent has been rebuilt (see Note [Building role parsers lazily]),
the inherited role's rebuild starts its 'MemoizeT' from the parent's memoized
parsers of those tables instead of from nothing, and the two roles share them.

A table's parsers are a function of the source, the table, and the role's
permissions on it and, through relationships, on the tables they lead to. So a
table is shared when both roles have equal permissions on it (select, insert,
update and delete), and all of its relationships lead to shared tables
('inheritedRoleSharing' computes the largest such set). Tables with remote
relationships, relationships to native queries, or computed fields returning
tables are not shared: their parsers depend on more than that. Only memoized
parsers keyed by a shared table are reused ('isSharedTableKey'); any other key
is built afresh, which is always correct.

For permissions to compare equal, the combined select permission of a role with
a single parent must not wrap the parent's filter in a one-element 'BoolOr'
(see 'combinedSelPermInfoToSelPermInfo').

A parent keeps only its memoized parsers of the tables it shares, evaluated, so
that it doesn't keep the rest of its memo alive. The parent's rebuild is forced
by the child's, if it hasn't happened yet: the rebuilds are lazy values in a
map built with 'fixIO', each looking up its parent's.

The eager build on apply, which checks for conflicts, doesn't share.
-}

-- | A value that isn't evaluated when its container is.
data Deferred a = Deferred ~a

-- | Whether a memoization key is the key of a table in a set (its source and
-- name, possibly with a field name).
isSharedTableKey :: (Typeable key) => HashSet (SourceName, TableName ('Postgres 'Vanilla)) -> key -> Bool
isSharedTableKey sharedTables key
  | Just table <- cast key = table `Set.member` sharedTables
  | Just (source, table, _ :: G.Name) <- cast key = (source, table) `Set.member` sharedTables
  | otherwise = False

-- | When a role inherits from a single role, its parent and the tables whose
-- parsers it can share with it: those on which both have the same
-- permissions, and whose relationships only lead to such tables.
--
-- A table's parsers are a function of the source, the table and the role's
-- permissions on it (and, through relationships, on other tables), so on such
-- a table a role and its parent build the same parsers. Tables with remote
-- relationships, relationships to native queries, or computed fields that
-- return tables are left out, as their parsers depend on more than that.
-- Only Postgres sources are considered.
inheritedRoleSharing :: HashMap RoleName Role -> SourceCache -> RoleName -> Maybe (RoleName, HashSet (SourceName, TableName ('Postgres 'Vanilla)))
inheritedRoleSharing roles sources role = do
  Role _ (ParentRoles parents) <- HashMap.lookup role roles
  [parent] <- pure $ toList parents
  pure
    ( parent,
      Set.fromList
        [ (_siName sourceInfo, table)
        | anySourceInfo <- HashMap.elems sources,
          Just (sourceInfo :: SourceInfo ('Postgres 'Vanilla)) <- [AB.unpackAnyBackend anySourceInfo],
          table <- toList $ sharedTables parent (_siTables sourceInfo)
        ]
    )
  where
    sharedTables parent tables =
      let candidates = HashMap.keysSet $ HashMap.filter (\tableInfo -> samePermissions parent tableInfo && all shareableField (fields tableInfo)) tables
       in closure candidates
      where
        -- remove tables with a relationship to a table outside the set, until none is left
        closure shared =
          let shared' = Set.filter (\table -> all (`Set.member` shared) (maybe [] relationshipTargets (HashMap.lookup table tables))) shared
           in if Set.size shared' == Set.size shared then shared else closure shared'
        relationshipTargets tableInfo = [target | FIRelationship relInfo <- fields tableInfo, RelTargetTable target <- [riTarget relInfo]]

    fields = HashMap.elems . _tciFieldInfoMap . _tiCoreInfo

    shareableField :: FieldInfo ('Postgres 'Vanilla) -> Bool
    shareableField = \case
      FIRemoteRelationship _ -> False
      FIRelationship relInfo -> case riTarget relInfo of
        RelTargetTable _ -> True
        _ -> False
      FIComputedField computedFieldInfo -> case computedFieldReturnType @('Postgres 'Vanilla) (_cfiReturnType computedFieldInfo) of
        ReturnsScalar _ -> True
        _ -> False
      FIColumn _ -> True

    samePermissions parent tableInfo =
      let permissions = _tiRolePermInfoMap tableInfo
       in case (HashMap.lookup role permissions, HashMap.lookup parent permissions) of
            (Nothing, Nothing) -> True
            (Just own, Just parents') ->
              _permSel own == _permSel parents'
                && _permIns own == _permIns parents'
                && _permUpd own == _permUpd parents'
                && _permDel own == _permDel parents'
            _ -> False

-- | See Note [Building role parsers lazily]
buildRoleContextLazily ::
  (MonadIO m, MonadError QErr m) =>
  RoleName ->
  -- | the eager build
  ExceptT QErr IO RoleContextValue ->
  -- | the rebuild, on the role's first request
  ExceptT QErr IO RoleContextValue ->
  m RoleContextValue
buildRoleContextLazily role eagerBuild build = do
  (RoleContext eagerFrontend eagerBackend, errors, G.SchemaIntrospection eagerIntrospection) <-
    liftEither =<< liftIO (runExceptT eagerBuild)
  -- The rebuild skips the schema checks, which is only sound if it builds the
  -- same schema as the eager build. Check that it has the same root fields: a
  -- cheap test that the build is still a function of its inputs.
  -- The shapes are evaluated in IO, so that they don't keep the eager parsers
  -- alive.
  eagerFrontendShape <- liftIO $ evaluate $ contextShape eagerFrontend
  eagerBackendShape <- liftIO $ traverse (evaluate . contextShape) eagerBackend
  rebuilt <-
    liftIO $ unsafeInterleaveIO do
      result <- runExceptT build
      pure do
        built@(RoleContext frontend backend, _, _) <- result
        unless (contextShape frontend == eagerFrontendShape && fmap contextShape backend == eagerBackendShape)
          $ throw500
          $ "the rebuilt context of role "
          <> roleNameToTxt role
          <> " doesn't have the root fields of the eager build"
        pure built
  let missing :: Text -> Either QErr a
      missing what = throw500 $ "the rebuilt context of role " <> roleNameToTxt role <> " has no " <> what
      withRebuilt :: (RoleContext GQLContext -> Maybe GQLContext) -> (GQLContext -> Either QErr a) -> Either QErr a
      withRebuilt select k = do
        (context, _, _) <- rebuilt
        maybe (missing "parser") k (select context)
      standIn select eager =
        GQLContext
          { gqlQueryParser = \s -> withRebuilt select \c -> gqlQueryParser c s,
            gqlQueryRootFieldNames = force (gqlQueryRootFieldNames eager),
            gqlMutationParser = case gqlMutationParser eager of
              Nothing -> Nothing
              Just _ -> Just \s -> withRebuilt select \c -> maybe (missing "mutation parser") ($ s) (gqlMutationParser c),
            gqlSubscriptionParser = case gqlSubscriptionParser eager of
              Nothing -> Nothing
              Just _ -> Just \s -> withRebuilt select \c -> maybe (missing "subscription parser") ($ s) (gqlSubscriptionParser c)
          }
  -- Evaluate everything we keep here, in IO: a pure binding could be inlined
  -- into the result as a thunk that still points at the eager parsers.
  liftIO do
    frontend <- evaluate $ standIn (Just . _rctxDefault) eagerFrontend
    backend <- traverse (evaluate . standIn _rctxBackend) eagerBackend
    roleContext <- evaluate $ RoleContext frontend backend
    introspection <-
      if role == adminRoleName
        then evaluate $ force eagerIntrospection
        else pure $ either (const mempty) (\(_, _, G.SchemaIntrospection i) -> i) rebuilt
    errors' <- evaluate errors
    pure (roleContext, errors', G.SchemaIntrospection introspection)

buildSchemaOptions ::
  (SQLGenCtx, Options.InferFunctionPermissions) ->
  HashSet ExperimentalFeature ->
  SchemaOptions
buildSchemaOptions
  ( SQLGenCtx stringifyNum dangerousBooleanCollapse _nullInNonNullableVariables noNullUnboundVariableDefault removeEmptySubscriptionResponses remoteNullForwardingPolicy optimizePermissionFilters bigqueryStringNumericInput namingConventionSep2023,
    functionPermsCtx
    )
  expFeatures =
    SchemaOptions
      { soStringifyNumbers = stringifyNum,
        soDangerousBooleanCollapse = dangerousBooleanCollapse,
        soRemoteNullForwardingPolicy = remoteNullForwardingPolicy,
        soInferFunctionPermissions = functionPermsCtx,
        soOptimizePermissionFilters = optimizePermissionFilters,
        soIncludeUpdateManyFields =
          if EFHideUpdateManyFields `Set.member` expFeatures
            then Options.Don'tIncludeUpdateManyFields
            else Options.IncludeUpdateManyFields,
        soIncludeAggregationPredicates =
          if EFHideAggregationPredicates `Set.member` expFeatures
            then Options.Don'tIncludeAggregationPredicates
            else Options.IncludeAggregationPredicates,
        soIncludeStreamFields =
          if EFHideStreamFields `Set.member` expFeatures
            then Options.Don'tIncludeStreamFields
            else Options.IncludeStreamFields,
        soBigQueryStringNumericInput = bigqueryStringNumericInput,
        soIncludeGroupByAggregateFields =
          if EFGroupByAggregations `Set.member` expFeatures
            then Options.IncludeGroupByAggregateFields
            else Options.ExcludeGroupByAggregateFields,
        soPostgresArrays =
          if EFDisablePostgresArrays `Set.member` expFeatures
            then Options.DontUsePostgresArrays
            else Options.UsePostgresArrays,
        soNoNullUnboundVariableDefault =
          noNullUnboundVariableDefault,
        soRemoveEmptySubscriptionResponses =
          removeEmptySubscriptionResponses,
        soNamingConventionSep2023 =
          namingConventionSep2023
      }

-- | The comparison expressions of every column type of every source, shared by
-- all roles. Each source's are built, all at once, when a role first needs
-- them; if that fails, every role builds its own.
--
-- They are built with a role that has no permissions: comparison expressions
-- don't depend on the role. See Note [Sharing comparison expressions between
-- roles] in Hasura.GraphQL.Schema.BoolExp.
buildSharedComparisons ::
  SchemaOptions ->
  SourceCache ->
  IO SharedComparisons
buildSharedComparisons schemaOptions =
  traverse \sourceInfo ->
    AB.dispatchAnyBackend @BackendSchema sourceInfo \(sourceInfo' :: SourceInfo b) ->
      fmap (AB.mkAnyBackend @b . SharedSourceComparisons . fromRight mempty)
        $ unsafeInterleaveIO
        $ runExceptT
        $ runMemoizeT
        $ runSourceSchema sharedContext schemaOptions sourceInfo'
        $ fmap HashMap.fromList
        $ for (sourceColumnTypes sourceInfo') \columnType ->
          (columnType,) <$> comparisonExps @b columnType
  where
    sharedContext =
      SchemaContext
        HasuraSchema
        ignoreRemoteRelationship
        (mkRoleNameSafe [NT.nonEmptyTextQQ|hasura-shared-comparison-expressions|])
        mempty

    -- the types of the columns and scalar computed fields of a source's tables
    sourceColumnTypes :: forall b. (BackendSchema b) => SourceInfo b -> [ColumnType b]
    sourceColumnTypes sourceInfo =
      Set.toList
        $ Set.fromList
          [ columnType
          | tableInfo <- HashMap.elems $ _siTables sourceInfo,
            fieldInfo <- HashMap.elems $ _tciFieldInfoMap $ _tiCoreInfo tableInfo,
            columnType <- case fieldInfo of
              FIColumn (SCIScalarColumn columnInfo) -> [ciType columnInfo]
              FIComputedField computedFieldInfo
                | ReturnsScalar scalarType <- computedFieldReturnType @b (_cfiReturnType computedFieldInfo) ->
                    [ColumnScalar scalarType]
              _ -> []
          ]

-- | What 'buildRoleContextLazily' checks the rebuild of a role's context has
-- in common with the eager build: its root field names, and whether it has
-- mutations and subscriptions. The fields are strict.
data RoleContextShape = RoleContextShape [G.Name] Bool Bool
  deriving (Eq)

contextShape :: GQLContext -> RoleContextShape
contextShape context =
  RoleContextShape
    (force $ gqlQueryRootFieldNames context)
    (isJust $ gqlMutationParser context)
    (isJust $ gqlSubscriptionParser context)

-- | Whether to check a role's schema for conflicting type definitions, see
-- Note [Building role parsers lazily].
data SchemaChecks = CheckSchema | SkipSchemaChecks
  deriving (Eq)

-- | Build the @QueryHasura@ context for a given role.
buildRoleContext ::
  forall m.
  (MonadError QErr m, MonadIO m) =>
  SchemaChecks ->
  SharedComparisons ->
  (SQLGenCtx, Options.InferFunctionPermissions) ->
  SourceCache ->
  HashMap RemoteSchemaName (RemoteSchemaCtx, MetadataObject) ->
  [ActionInfo] ->
  AnnotatedCustomTypes ->
  RoleName ->
  Options.RemoteSchemaPermissions ->
  Set.HashSet ExperimentalFeature ->
  ApolloFederationStatus ->
  Maybe SchemaRegistryContext ->
  m RoleContextValue
buildRoleContext checks sharedComparisons options sources remotes actions customTypes role remoteSchemaPermsCtx expFeatures apolloFederationStatus mSchemaRegistryContext =
  fst <$> buildRoleContextFrom noMemoizedParsers checks sharedComparisons options sources remotes actions customTypes role remoteSchemaPermsCtx expFeatures apolloFederationStatus mSchemaRegistryContext

-- | 'buildRoleContext', starting from parsers memoized before (see
-- 'inheritedRoleSharing'), and returning the parsers it memoized.
buildRoleContextFrom ::
  forall m.
  (MonadError QErr m, MonadIO m) =>
  MemoizedParsers ->
  SchemaChecks ->
  SharedComparisons ->
  (SQLGenCtx, Options.InferFunctionPermissions) ->
  SourceCache ->
  HashMap RemoteSchemaName (RemoteSchemaCtx, MetadataObject) ->
  [ActionInfo] ->
  AnnotatedCustomTypes ->
  RoleName ->
  Options.RemoteSchemaPermissions ->
  Set.HashSet ExperimentalFeature ->
  ApolloFederationStatus ->
  Maybe SchemaRegistryContext ->
  m (RoleContextValue, MemoizedParsers)
buildRoleContextFrom initialParsers checks sharedComparisons options sources remotes actions customTypes role remoteSchemaPermsCtx expFeatures apolloFederationStatus mSchemaRegistryContext = do
  let schemaOptions = buildSchemaOptions options expFeatures
      schemaContext =
        SchemaContext
          HasuraSchema
          ( remoteRelationshipField
              schemaContext
              schemaOptions
              sources
              (fst <$> remotes)
              remoteSchemaPermsCtx
              IncludeRemoteSourceRelationship
          )
          role
          sharedComparisons
      -- See Note [Sharing the backend-only schema]
      separateBackendSchema = needsSeparateBackendSchema role sources
  runMemoizeTFrom initialParsers $ do
    -- build all sources (`apolloFedTableParsers` contains all the parsers and
    -- type names, which are eligible for the `_Entity` Union)
    (sourcesQueryFields, sourcesMutationFrontendFields, sourcesMutationBackendFields, sourcesSubscriptionFields, apolloFedTableParsers) <-
      fmap mconcat $ for (toList sources) \sourceInfo ->
        AB.dispatchAnyBackend @BackendSchema sourceInfo $ buildSource schemaContext schemaOptions separateBackendSchema

    -- build all actions
    -- we use the source context due to how async query relationships are implemented
    (actionsQueryFields, actionsMutationFields, actionsSubscriptionFields) <-
      runActionSchema schemaContext schemaOptions
        $ fmap mconcat
        $ for actions \action -> do
          queryFields <- buildActionQueryFields customTypes action
          mutationFields <- buildActionMutationFields customTypes action
          subscriptionFields <- buildActionSubscriptionFields customTypes action
          pure (queryFields, mutationFields, subscriptionFields)

    -- build all remote schemas
    -- we only keep the ones that don't result in a name conflict
    (remoteSchemaFields, !remoteSchemaErrors) <-
      runRemoteSchema schemaContext (soRemoteNullForwardingPolicy schemaOptions)
        $ buildAndValidateRemoteSchemas remotes sourcesQueryFields sourcesMutationBackendFields actionsQueryFields actionsMutationFields role remoteSchemaPermsCtx
    let remotesQueryFields = concatMap (\(n, rf) -> (n,) <$> piQuery rf) remoteSchemaFields
        remotesMutationFields = concat $ mapMaybe (\(n, rf) -> fmap (n,) <$> piMutation rf) remoteSchemaFields
        remotesSubscriptionFields = concat $ mapMaybe (\(n, rf) -> fmap (n,) <$> piSubscription rf) remoteSchemaFields
        apolloQueryFields = apolloRootFields apolloFederationStatus apolloFedTableParsers

    mutationParserFrontend <-
      buildMutationParser sourcesMutationFrontendFields remotesMutationFields actionsMutationFields
    mutationParserBackend <-
      if separateBackendSchema
        then buildMutationParser sourcesMutationBackendFields remotesMutationFields actionsMutationFields
        else pure mutationParserFrontend
    subscriptionParser <-
      buildSubscriptionParser sourcesSubscriptionFields remotesSubscriptionFields actionsSubscriptionFields
    queryParserFrontend <-
      buildQueryParser sourcesQueryFields apolloQueryFields remotesQueryFields actionsQueryFields mutationParserFrontend subscriptionParser
    queryParserBackend <-
      if separateBackendSchema
        then buildQueryParser sourcesQueryFields apolloQueryFields remotesQueryFields actionsQueryFields mutationParserBackend subscriptionParser
        else pure queryParserFrontend

    -- In order to catch errors early, we attempt to generate the data
    -- required for introspection, which ends up doing a few correctness
    -- checks in the GraphQL schema. Furthermore, we want to persist this
    -- information in the case of the admin role.
    !introspectionSchema <- do
      result <-
        if checks == SkipSchemaChecks && isNothing mSchemaRegistryContext
          then pure $ G.SchemaIntrospection mempty
          else
            throwOnConflictingDefinitions
              $ convertToSchemaIntrospection
              <$> buildIntrospectionSchema
                (P.parserType queryParserBackend)
                (P.parserType <$> mutationParserBackend)
                (P.parserType <$> subscriptionParser)
      pure
        $
        -- TODO(nicuveo,sam): we treat the admin role differently in this function,
        -- which is a bit inelegant; we might want to refactor this function and
        -- split it into several steps, so that we can make a separate function for
        -- the admin role that reuses the common parts and avoid such tests.
        -- There's also the involvement of the Schema Registry feature in this step
        -- which makes it furthermore inelegant
        case mSchemaRegistryContext of
          Nothing ->
            if role == adminRoleName
              then result
              else G.SchemaIntrospection mempty
          Just _ -> result

    when (checks == CheckSchema && separateBackendSchema)
      $ void
      . throwOnConflictingDefinitions
      $ buildIntrospectionSchema
        (P.parserType queryParserFrontend)
        (P.parserType <$> mutationParserFrontend)
        (P.parserType <$> subscriptionParser)

    let queryRootFieldNamesFrontend = queryRootFieldNamesOf queryParserFrontend
        queryRootFieldNamesBackend = queryRootFieldNamesOf queryParserBackend

    -- (since we're running this in parallel in caller, be strict)
    let !frontendContext =
          GQLContext
            (finalizeParser queryParserFrontend)
            queryRootFieldNamesFrontend
            (finalizeParser <$> mutationParserFrontend)
            (finalizeParser <$> subscriptionParser)
        !backendContext =
          if separateBackendSchema
            then
              GQLContext
                (finalizeParser queryParserBackend)
                queryRootFieldNamesBackend
                (finalizeParser <$> mutationParserBackend)
                (finalizeParser <$> subscriptionParser)
            else frontendContext

    pure
      ( RoleContext frontendContext $ Just backendContext,
        remoteSchemaErrors,
        introspectionSchema
      )
  where
    buildSource ::
      forall b.
      (BackendSchema b) =>
      SchemaContext ->
      SchemaOptions ->
      -- whether to build separate backend-only mutation fields
      Bool ->
      SourceInfo b ->
      MemoizeT
        m
        ( [FieldParser (NamespacedField (QueryRootField UnpreparedValue))], -- query fields
          [FieldParser (NamespacedField (MutationRootField UnpreparedValue))], -- mutation backend fields
          [FieldParser (NamespacedField (MutationRootField UnpreparedValue))], -- mutation frontend fields
          [FieldParser (NamespacedField (QueryRootField UnpreparedValue))], -- subscription fields
          [(G.Name, Parser 'Output ApolloFederationParserFunction)] -- apollo federation tables
        )
    buildSource schemaContext schemaOptions separateBackendFields sourceInfo@(SourceInfo {..}) =
      runSourceSchema schemaContext schemaOptions sourceInfo do
        let validFunctions = takeValidFunctions _siFunctions
            validNativeQueries = takeValidNativeQueries _siNativeQueries
            validStoredProcedures = takeValidStoredProcedures _siStoredProcedures
            validTables = takeValidTables _siTables
            mkRootFieldName = _rscRootFields _siCustomization
            makeTypename = SC._rscTypeNames _siCustomization
        (uncustomizedQueryRootFields, uncustomizedSubscriptionRootFields, apolloFedTableParsers) <-
          buildQueryAndSubscriptionFields mkRootFieldName sourceInfo validTables validFunctions validNativeQueries validStoredProcedures
        mutationFrontendFields <- buildMutationFields mkRootFieldName frontendScenario sourceInfo validTables validFunctions
        mutationBackendFields <-
          if separateBackendFields
            then buildMutationFields mkRootFieldName backendScenario sourceInfo validTables validFunctions
            else pure mutationFrontendFields
        (,,,,apolloFedTableParsers)
          <$> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__query))
            (pure uncustomizedQueryRootFields)
          <*> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__mutation_frontend))
            (pure mutationFrontendFields)
          <*> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__mutation_backend))
            (pure mutationBackendFields)
          <*> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__subscription))
            (pure uncustomizedSubscriptionRootFields)

buildRelayRoleContext ::
  forall m.
  (MonadError QErr m, MonadIO m) =>
  (SQLGenCtx, Options.InferFunctionPermissions) ->
  SourceCache ->
  [ActionInfo] ->
  AnnotatedCustomTypes ->
  RoleName ->
  Set.HashSet ExperimentalFeature ->
  m (RoleContext GQLContext)
buildRelayRoleContext options sources actions customTypes role expFeatures = do
  let schemaOptions = buildSchemaOptions options expFeatures
      -- TODO: At the time of writing this, remote schema queries are not supported in relay.
      -- When they are supported, we should get do what `buildRoleContext` does. Since, they
      -- are not supported yet, we use `mempty` below for `RemoteSchemaMap`.
      schemaContext =
        SchemaContext
          (RelaySchema $ nodeInterface sources)
          -- Remote relationships aren't currently supported in Relay, due to type conflicts, and
          -- introspection issues such as https://github.com/hasura/graphql-engine/issues/5144.
          ignoreRemoteRelationship
          role
          mempty
      -- See Note [Sharing the backend-only schema]
      separateBackendSchema = needsSeparateBackendSchema role sources
  runMemoizeT do
    -- build all sources, and the node root
    (node, fieldsList) <- do
      node <- fmap NotNamespaced <$> nodeField sources schemaContext schemaOptions
      fieldsList <-
        for (toList sources) \sourceInfo ->
          AB.dispatchAnyBackend @BackendSchema sourceInfo (buildSource schemaContext schemaOptions separateBackendSchema)
      pure (node, fieldsList)

    let (queryFields, mutationFrontendFields, mutationBackendFields, subscriptionFields) = mconcat fieldsList
        allQueryFields = node : queryFields
        allSubscriptionFields = node : subscriptionFields

    -- build all actions
    -- we only build mutations in the relay schema
    actionsMutationFields <-
      runActionSchema schemaContext schemaOptions
        $ fmap concat
        $ traverse (buildActionMutationFields customTypes) actions

    -- Remote schema mutations aren't exposed in relay because many times it throws
    -- the conflicting definitions error between the relay types like `Node`, `PageInfo` etc
    mutationParserFrontend <-
      buildMutationParser mutationFrontendFields mempty actionsMutationFields
    mutationParserBackend <-
      if separateBackendSchema
        then buildMutationParser mutationBackendFields mempty actionsMutationFields
        else pure mutationParserFrontend
    subscriptionParser <-
      buildSubscriptionParser allSubscriptionFields [] []
    queryParserFrontend <-
      queryWithIntrospectionHelper allQueryFields mutationParserFrontend subscriptionParser
    queryParserBackend <-
      if separateBackendSchema
        then queryWithIntrospectionHelper allQueryFields mutationParserBackend subscriptionParser
        else pure queryParserFrontend

    -- In order to catch errors early, we attempt to generate the data
    -- required for introspection, which ends up doing a few correctness
    -- checks in the GraphQL schema.
    void
      . throwOnConflictingDefinitions
      $ buildIntrospectionSchema
        (P.parserType queryParserBackend)
        (P.parserType <$> mutationParserBackend)
        (P.parserType <$> subscriptionParser)
    when separateBackendSchema
      $ void
      . throwOnConflictingDefinitions
      $ buildIntrospectionSchema
        (P.parserType queryParserFrontend)
        (P.parserType <$> mutationParserFrontend)
        (P.parserType <$> subscriptionParser)

    let relayFrontendFieldNames = queryRootFieldNamesOf queryParserFrontend
        relayBackendFieldNames = queryRootFieldNamesOf queryParserBackend
        frontendContext =
          GQLContext
            (finalizeParser queryParserFrontend)
            relayFrontendFieldNames
            (finalizeParser <$> mutationParserFrontend)
            (finalizeParser <$> subscriptionParser)
        backendContext =
          if separateBackendSchema
            then
              GQLContext
                (finalizeParser queryParserBackend)
                relayBackendFieldNames
                (finalizeParser <$> mutationParserBackend)
                (finalizeParser <$> subscriptionParser)
            else frontendContext

    pure $ RoleContext frontendContext $ Just backendContext
  where
    buildSource ::
      forall b.
      (BackendSchema b) =>
      SchemaContext ->
      SchemaOptions ->
      -- whether to build separate backend-only mutation fields
      Bool ->
      SourceInfo b ->
      MemoizeT
        m
        ( [FieldParser (NamespacedField (QueryRootField UnpreparedValue))],
          [FieldParser (NamespacedField (MutationRootField UnpreparedValue))],
          [FieldParser (NamespacedField (MutationRootField UnpreparedValue))],
          [FieldParser (NamespacedField (QueryRootField UnpreparedValue))]
        )
    buildSource schemaContext schemaOptions separateBackendFields sourceInfo@(SourceInfo {..}) = do
      runSourceSchema schemaContext schemaOptions sourceInfo do
        let validFunctions = takeValidFunctions _siFunctions
            validTables = takeValidTables _siTables
            mkRootFieldName = _rscRootFields _siCustomization
            makeTypename = SC._rscTypeNames _siCustomization
        (uncustomizedQueryRootFields, uncustomizedSubscriptionRootFields) <-
          buildRelayQueryAndSubscriptionFields mkRootFieldName sourceInfo validTables validFunctions
        mutationFrontendFields <- buildMutationFields mkRootFieldName frontendScenario sourceInfo validTables validFunctions
        mutationBackendFields <-
          if separateBackendFields
            then buildMutationFields mkRootFieldName backendScenario sourceInfo validTables validFunctions
            else pure mutationFrontendFields
        (,,,)
          <$> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__query))
            (pure uncustomizedQueryRootFields)
          <*> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__mutation_frontend))
            (pure mutationFrontendFields)
          <*> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__mutation_backend))
            (pure mutationBackendFields)
          <*> customizeFields
            _siCustomization
            (makeTypename <> MkTypename (<> Name.__subscription))
            (pure uncustomizedSubscriptionRootFields)

-- | Whether the given role needs a separate schema for sessions that are
-- allowed to use backend-only permissions.
--
-- See Note [Sharing the backend-only schema]
needsSeparateBackendSchema :: RoleName -> SourceCache -> Bool
needsSeparateBackendSchema role =
  any \sourceInfo -> AB.dispatchAnyBackend @BackendSchema sourceInfo sourceNeedsSeparateBackendSchema
  where
    sourceNeedsSeparateBackendSchema :: forall b. SourceInfo b -> Bool
    sourceNeedsSeparateBackendSchema SourceInfo {..} =
      -- with a root field namespace, the namespace types of the two
      -- schemas have different names (see 'Name.__mutation_backend')
      --
      -- TODO: this is more conservative than needed. When the role has no
      -- mutation root field in a namespaced source (e.g. a role with only
      -- select permissions), 'customizeNamespace' adds no namespace type for
      -- its mutations, so the two schemas are still the same and could be
      -- shared. Checking for that would mean mirroring here which permissions
      -- give rise to mutation root fields, so only worth it if many roles of
      -- projects with namespaced sources are read-only.
      isJust (_rscRootNamespace _siCustomization)
        || any (hasBackendOnlyPermission . getRolePermInfo role) _siTables

{- Note [Sharing the backend-only schema]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Every role gets two GraphQL contexts: one for normal sessions ("frontend") and
one for sessions that are allowed to use backend-only permissions ("backend"),
see Note [Backend only permissions] and 'makeGQLContext'. The two only differ
in the insert, update and delete root fields of backend-only permissions, which
'guardBackendOnly' leaves out of the frontend schema. 'Scenario' is abstract, so
that is the only place where the schemas can diverge, and
'hasBackendOnlyPermission' tells whether it can leave out anything for a role.

When a role has no backend-only permission at all, the two schemas are the
same, so we build the mutation fields, the root parsers and the introspection
check only once, and use the same 'GQLContext' for both. This saves CPU time
and memory for every role whenever a schema is built.

We only share when no source has a root field namespace: the namespace object
types are named differently in the two schemas.
-}

-- | Builds the schema context for unauthenticated users.
--
-- This context is used whenever the user queries the engine with a role that is
-- unknown, and therefore not present in the context map. Before remote schema
-- permissions were introduced, remotes were considered to be a public entity,
-- and we therefore allowed an unknown role also to query the remotes. To
-- maintain backwards compatibility, we check if remote schema permissions are
-- enabled; remote schemas will only be available to unauthenticated users if
-- permissions aren't enabled.
unauthenticatedContext ::
  forall m.
  ( MonadError QErr m,
    MonadIO m
  ) =>
  (SQLGenCtx, Options.InferFunctionPermissions) ->
  SourceCache ->
  HashMap RemoteSchemaName (RemoteSchemaCtx, MetadataObject) ->
  Set.HashSet ExperimentalFeature ->
  Options.RemoteSchemaPermissions ->
  m (GQLContext, HashSet InconsistentMetadata)
unauthenticatedContext options sources allRemotes expFeatures remoteSchemaPermsCtx = do
  let schemaOptions = buildSchemaOptions options expFeatures
      fakeSchemaContext =
        SchemaContext
          HasuraSchema
          ( remoteRelationshipField
              fakeSchemaContext
              schemaOptions
              sources
              (fst <$> allRemotes)
              remoteSchemaPermsCtx
              -- A remote schema is available in an unauthenticated context when the
              -- remote schema permissions are disabled but sources are by default
              -- not accessible to the unauthenticated context. Therefore,
              -- the remote source relationship building is skipped.
              ExcludeRemoteSourceRelationship
          )
          fakeRole
          mempty
      -- chosen arbitrarily to be as improbable as possible
      fakeRole = mkRoleNameSafe [NT.nonEmptyTextQQ|MyNameIsOzymandiasKingOfKingsLookOnMyWorksYeMightyAndDespair|]

  runMemoizeT do
    (queryFields, mutationFields, subscriptionFields, remoteErrors) <- case remoteSchemaPermsCtx of
      Options.EnableRemoteSchemaPermissions ->
        -- Permissions are enabled, unauthenticated users have access to nothing.
        pure ([], [], [], mempty)
      Options.DisableRemoteSchemaPermissions -> do
        -- Permissions are disabled, unauthenticated users have access to remote schemas.
        (remoteFields, remoteSchemaErrors) <-
          runRemoteSchema fakeSchemaContext (soRemoteNullForwardingPolicy schemaOptions)
            $ buildAndValidateRemoteSchemas allRemotes [] [] [] [] fakeRole remoteSchemaPermsCtx
        pure
          ( (\(n, rf) -> fmap (fmap (RFRemote n)) rf) <$> concatMap (\(n, q) -> (n,) <$> piQuery q) remoteFields,
            (\(n, rf) -> fmap (fmap (RFRemote n)) rf) <$> concat (mapMaybe (\(n, q) -> fmap (n,) <$> piMutation q) remoteFields),
            (\(n, rf) -> fmap (fmap (RFRemote n)) rf) <$> concat (mapMaybe (\(n, q) -> fmap (n,) <$> piSubscription q) remoteFields),
            remoteSchemaErrors
          )
    mutationParser <-
      whenMaybe (not $ null mutationFields)
        $ safeSelectionSet mutationRoot (Just $ G.Description "mutation root") mutationFields
        <&> fmap (flattenNamespaces . fmap typenameToNamespacedRawRF)
    subscriptionParser <-
      whenMaybe (not $ null subscriptionFields)
        $ safeSelectionSet subscriptionRoot (Just $ G.Description "subscription root") subscriptionFields
        <&> fmap (flattenNamespaces . fmap typenameToNamespacedRawRF)
    queryParser <- queryWithIntrospectionHelper queryFields mutationParser Nothing
    void
      . throwOnConflictingDefinitions
      $ buildIntrospectionSchema
        (P.parserType queryParser)
        (P.parserType <$> mutationParser)
        (P.parserType <$> subscriptionParser)
    let unauthFieldNames = queryRootFieldNamesOf queryParser
    pure (GQLContext (finalizeParser queryParser) unauthFieldNames (finalizeParser <$> mutationParser) (finalizeParser <$> subscriptionParser), remoteErrors)

-------------------------------------------------------------------------------
-- Building parser fields

buildAndValidateRemoteSchemas ::
  forall m.
  ( MonadError QErr m,
    MonadIO m
  ) =>
  HashMap RemoteSchemaName (RemoteSchemaCtx, MetadataObject) ->
  [FieldParser (NamespacedField (QueryRootField UnpreparedValue))] -> -- Sources query fields
  [FieldParser (NamespacedField (MutationRootField UnpreparedValue))] -> -- Sources mutation fields
  [FieldParser (QueryRootField UnpreparedValue)] -> -- Action query fields
  [FieldParser (MutationRootField UnpreparedValue)] -> -- Action mutation fields
  RoleName ->
  Options.RemoteSchemaPermissions ->
  SchemaT
    ( SchemaContext,
      Options.RemoteNullForwardingPolicy,
      MkTypename,
      CustomizeRemoteFieldName
    )
    (MemoizeT m)
    ([(RemoteSchemaName, RemoteSchemaParser)], HashSet InconsistentMetadata)
buildAndValidateRemoteSchemas remotes sourcesQueryFields sourcesMutationFields actionQueryFields actionMutationFields role remoteSchemaPermsCtx =
  runWriterT $ foldlM step [] (HashMap.elems remotes)
  where
    getFieldName = P.getName . P.fDefinition

    sourcesQueryFieldNames = getFieldName <$> sourcesQueryFields
    sourcesMutationFieldNames = getFieldName <$> sourcesMutationFields

    step validatedSchemas (remoteSchemaContext, metadataId) = do
      let previousSchemasQueryFieldNames = map getFieldName $ concatMap (piQuery . snd) validatedSchemas
          previousSchemasMutationFieldNames = map getFieldName $ concat $ mapMaybe (piMutation . snd) validatedSchemas
          reportInconsistency reason = tell $ Set.singleton $ InconsistentObject reason Nothing metadataId
      maybeParser <- lift $ buildRemoteSchemaParser remoteSchemaPermsCtx role remoteSchemaContext
      case maybeParser of
        Nothing -> pure validatedSchemas
        Just remoteSchemaParser -> do
          (_, inconsistencies) <- listen $ do
            let newSchemaQueryFieldNames = map getFieldName $ piQuery remoteSchemaParser
                newSchemaMutationFieldNames = foldMap (map getFieldName) $ piMutation remoteSchemaParser
            -- First we check for conflicts in query_root:
            --   - between this remote and the previous ones:
            for_
              (duplicates $ newSchemaQueryFieldNames <> previousSchemasQueryFieldNames)
              \name -> reportInconsistency $ "Duplicate remote field " <> squote name
            --   - between this remote and the sources:
            for_ (duplicates $ newSchemaQueryFieldNames <> sourcesQueryFieldNames)
              $ \name -> reportInconsistency $ "Field cannot be overwritten by remote field " <> squote name
            -- Ditto, but for mutations - i.e. with mutation_root:
            unless (null newSchemaMutationFieldNames) do
              --   - between this remote and the previous ones:
              for_ (duplicates $ newSchemaMutationFieldNames <> previousSchemasMutationFieldNames)
                $ \name -> reportInconsistency $ "Duplicate remote field " <> squote name
              --   - between this remote and the sources:
              for_ (duplicates $ newSchemaMutationFieldNames <> sourcesMutationFieldNames)
                $ \name -> reportInconsistency $ "Field cannot be overwritten by remote field " <> squote name
            -- No need to check for conflicts between subscription fields, since
            -- remote subscriptions aren't supported yet.

            -- check for conflicting types of remote schemas with existing sources and actions schema
            let collectedTypes =
                  P.collectTypeDefinitions @MetadataObjId
                    [ -- sources and actions schema
                      P.TypeDefinitionsWrapper $ map P.fDefinition sourcesQueryFields,
                      P.TypeDefinitionsWrapper $ map P.fDefinition sourcesMutationFields,
                      P.TypeDefinitionsWrapper $ map P.fDefinition actionQueryFields,
                      P.TypeDefinitionsWrapper $ map P.fDefinition actionMutationFields,
                      -- remote schema
                      P.TypeDefinitionsWrapper $ map P.fDefinition $ piQuery remoteSchemaParser,
                      P.TypeDefinitionsWrapper $ map P.fDefinition <$> piMutation remoteSchemaParser
                    ]
            onLeft_ collectedTypes $ \conflictingTypes ->
              reportInconsistency $ "Conflicting types: " <> fromErrorMessage (toErrorValue conflictingTypes)

          -- Only add this new remote to the list if there was no error
          pure
            $ if Set.null inconsistencies
              then (_rscName remoteSchemaContext, remoteSchemaParser) : validatedSchemas
              else validatedSchemas

buildRemoteSchemaParser ::
  forall m.
  (MonadError QErr m, MonadIO m) =>
  Options.RemoteSchemaPermissions ->
  RoleName ->
  RemoteSchemaCtx ->
  SchemaT
    ( SchemaContext,
      Options.RemoteNullForwardingPolicy,
      MkTypename,
      CustomizeRemoteFieldName
    )
    (MemoizeT m)
    (Maybe RemoteSchemaParser)
buildRemoteSchemaParser remoteSchemaPermsCtx roleName context = do
  let maybeIntrospection = getIntrospectionResult remoteSchemaPermsCtx roleName context
  for maybeIntrospection \introspection -> do
    RemoteSchemaParser {..} <- buildRemoteParser introspection (_rscRemoteRelationships context) (_rscInfo context)
    pure $ RemoteSchemaParser (setOrigin piQuery) (setOrigin <$> piMutation) (setOrigin <$> piSubscription)
  where
    setOrigin = fmap (P.setFieldParserOrigin (MORemoteSchema (_rscName context)))

-- | `buildQueryAndSubscriptionFields` builds the query and the subscription
--   fields of the tables tracked in the source. The query root fields and
--   the subscription root fields may not be equal because a root field may be
--   enabled in the `query_root_field` and not in the `subscription_root_field`,
--   so a tuple of array of field parsers corresponding to query field parsers and
--   subscription field parsers.
buildQueryAndSubscriptionFields ::
  forall b r m.
  (MonadBuildSchema b r m) =>
  MkRootFieldName ->
  SourceInfo b ->
  TableCache b ->
  FunctionCache b ->
  NativeQueryCache b ->
  StoredProcedureCache b ->
  SchemaT
    r
    m
    ( [P.FieldParser (QueryRootField UnpreparedValue)],
      [P.FieldParser (SubscriptionRootField UnpreparedValue)],
      [(G.Name, Parser 'Output ApolloFederationParserFunction)]
    )
buildQueryAndSubscriptionFields mkRootFieldName sourceInfo tables (takeExposedAs FEAQuery -> functions) nativeQueries storedProcedures = do
  roleName <- retrieve scRole
  functionPermsCtx <- retrieve Options.soInferFunctionPermissions
  functionSelectExpParsers <-
    concat
      . catMaybes
      <$> for (HashMap.toList functions) \(functionName, functionInfo) -> runMaybeT $ do
        guard
          $ roleName
          == adminRoleName
          || case HashMap.lookup roleName (_fiPermissions functionInfo) of
            Just (FAAllowed _) -> True
            -- See Note [Function argument presets]
            Just FAConflictingPresets -> False
            Nothing -> functionPermsCtx == Options.InferFunctionPermissions
        let targetReturnName = _fiReturnType functionInfo
        lift $ mkRFs $ buildFunctionQueryFields mkRootFieldName functionName functionInfo targetReturnName
  nativeQueryRootFields <-
    buildNativeQueryFields sourceInfo nativeQueries

  storedProceduresRootFields <-
    buildStoredProcedureFields sourceInfo storedProcedures

  (tableQueryFields, tableSubscriptionFields, apolloFedTableParsers) <-
    unzip3
      . catMaybes
      <$> for (HashMap.toList tables) \(tableName, tableInfo) -> runMaybeT $ do
        tableIdentifierName <- getTableIdentifierName @b tableInfo
        lift $ buildTableQueryAndSubscriptionFields mkRootFieldName tableName tableInfo tableIdentifierName

  let tableQueryRootFields = fmap mkRF $ concat tableQueryFields
      tableSubscriptionRootFields = fmap mkRF $ concat tableSubscriptionFields

  pure
    ( tableQueryRootFields <> functionSelectExpParsers <> nativeQueryRootFields <> storedProceduresRootFields,
      tableSubscriptionRootFields <> functionSelectExpParsers <> nativeQueryRootFields,
      catMaybes apolloFedTableParsers
    )
  where
    mkRFs = mkRootFields sourceName sourceConfig queryTagsConfig QDBR
    mkRF = mkRootField sourceName sourceConfig queryTagsConfig QDBR
    sourceName = _siName sourceInfo
    sourceConfig = _siConfiguration sourceInfo
    queryTagsConfig = _siQueryTagsConfig sourceInfo

runMaybeTmempty :: (Monad m, Monoid a) => MaybeT m a -> m a
runMaybeTmempty = (`onNothingM` (pure mempty)) . runMaybeT

buildNativeQueryFields ::
  forall b r m.
  (MonadBuildSchema b r m) =>
  SourceInfo b ->
  NativeQueryCache b ->
  SchemaT r m [P.FieldParser (QueryRootField UnpreparedValue)]
buildNativeQueryFields sourceInfo nativeQueries = runMaybeTmempty $ do
  roleName <- retrieve scRole

  map mkRF . catMaybes <$> for (HashMap.elems nativeQueries) \nativeQuery -> do
    -- only include this native query in the schema
    -- if the current role is admin, or we have a select permission
    -- for this role (this is the broad strokes check. later, we'll filter
    -- more granularly on columns and then rows)
    guard
      $ roleName
      == adminRoleName
      || roleName
      `HashMap.member` _lmiPermissions (_nqiReturns nativeQuery)

    lift (buildNativeQueryRootFields nativeQuery)
  where
    mkRF ::
      FieldParser (QueryDB b (RemoteRelationshipField UnpreparedValue) (UnpreparedValue b)) ->
      FieldParser (QueryRootField UnpreparedValue)
    mkRF = mkRootField sourceName sourceConfig queryTagsConfig QDBR
    sourceName = _siName sourceInfo
    sourceConfig = _siConfiguration sourceInfo
    queryTagsConfig = _siQueryTagsConfig sourceInfo

buildStoredProcedureFields ::
  forall b r m.
  (MonadBuildSchema b r m) =>
  SourceInfo b ->
  StoredProcedureCache b ->
  SchemaT r m [P.FieldParser (QueryRootField UnpreparedValue)]
buildStoredProcedureFields sourceInfo storedProcedures = runMaybeTmempty $ do
  roleName <- retrieve scRole

  map mkRF . catMaybes <$> for (HashMap.elems storedProcedures) \storedProcedure -> do
    -- only include this stored procedure in the schema
    -- if the current role is admin, or we have a select permission
    -- for this role (this is the broad strokes check. later, we'll filter
    -- more granularly on columns and then rows)
    guard
      $ roleName
      == adminRoleName
      || roleName
      `HashMap.member` _lmiPermissions (_spiReturns storedProcedure)

    lift (buildStoredProcedureRootFields storedProcedure)
  where
    mkRF ::
      FieldParser (QueryDB b (RemoteRelationshipField UnpreparedValue) (UnpreparedValue b)) ->
      FieldParser (QueryRootField UnpreparedValue)
    mkRF = mkRootField sourceName sourceConfig queryTagsConfig QDBR
    sourceName = _siName sourceInfo
    sourceConfig = _siConfiguration sourceInfo
    queryTagsConfig = _siQueryTagsConfig sourceInfo

buildRelayQueryAndSubscriptionFields ::
  forall b r m.
  (MonadBuildSchema b r m) =>
  MkRootFieldName ->
  SourceInfo b ->
  TableCache b ->
  FunctionCache b ->
  SchemaT r m ([P.FieldParser (QueryRootField UnpreparedValue)], [P.FieldParser (SubscriptionRootField UnpreparedValue)])
buildRelayQueryAndSubscriptionFields mkRootFieldName sourceInfo tables (takeExposedAs FEAQuery -> functions) = do
  roleName <- retrieve scRole
  (tableConnectionQueryFields, tableConnectionSubscriptionFields) <-
    unzip
      . catMaybes
      <$> for (HashMap.toList tables) \(tableName, tableInfo) -> runMaybeT do
        tableIdentifierName <- getTableIdentifierName @b tableInfo
        SelPermInfo {..} <- hoistMaybe $ tableSelectPermissions roleName tableInfo
        pkeyColumns <- hoistMaybe $ tableInfo ^? tiCoreInfo . tciPrimaryKey . _Just . pkColumns
        relayRootFields <- lift $ mkRFs $ buildTableRelayQueryFields mkRootFieldName tableName tableInfo tableIdentifierName pkeyColumns
        let includeRelayWhen True = Just relayRootFields
            includeRelayWhen False = Nothing
        pure
          ( includeRelayWhen (isRootFieldAllowed QRFTSelect spiAllowedQueryRootFields),
            includeRelayWhen (isRootFieldAllowed SRFTSelect spiAllowedSubscriptionRootFields)
          )

  functionConnectionFields <- for (HashMap.toList functions) $ \(functionName, functionInfo) -> runMaybeT do
    let returnTableName = _fiReturnType functionInfo

    -- FIXME: only extract the TableInfo once to avoid redundant cache lookups
    returnTableInfo <- lift $ askTableInfo returnTableName
    pkeyColumns <- MaybeT $ (^? tiCoreInfo . tciPrimaryKey . _Just . pkColumns) <$> pure returnTableInfo
    lift $ mkRFs $ buildFunctionRelayQueryFields mkRootFieldName functionName functionInfo returnTableName pkeyColumns
  pure
    $ ( concat $ catMaybes $ tableConnectionQueryFields <> functionConnectionFields,
        concat $ catMaybes $ tableConnectionSubscriptionFields <> functionConnectionFields
      )
  where
    mkRFs = mkRootFields sourceName sourceConfig queryTagsConfig QDBR
    sourceName = _siName sourceInfo
    sourceConfig = _siConfiguration sourceInfo
    queryTagsConfig = _siQueryTagsConfig sourceInfo

buildMutationFields ::
  forall b r m.
  (MonadBuildSchema b r m) =>
  MkRootFieldName ->
  Scenario ->
  SourceInfo b ->
  TableCache b ->
  FunctionCache b ->
  SchemaT r m [P.FieldParser (MutationRootField UnpreparedValue)]
buildMutationFields mkRootFieldName scenario sourceInfo tables (takeExposedAs FEAMutation -> functions) = do
  roleName <- retrieve scRole
  tableMutations <- for (HashMap.toList tables) \(tableName, tableInfo) -> do
    tableIdentifierName <- getTableIdentifierName @b tableInfo
    inserts <-
      mkRFs (MDBR . MDBInsert) $ buildTableInsertMutationFields mkRootFieldName scenario tableName tableInfo tableIdentifierName
    updates <-
      mkRFs (MDBR . MDBUpdate) $ buildTableUpdateMutationFields scenario tableInfo tableIdentifierName
    deletes <-
      mkRFs (MDBR . MDBDelete) $ buildTableDeleteMutationFields mkRootFieldName scenario tableName tableInfo tableIdentifierName
    pure $ concat [inserts, updates, deletes]
  functionMutations <- for (HashMap.toList functions) \(functionName, functionInfo) -> runMaybeT $ do
    let targetTableName = _fiReturnType functionInfo

    -- A function exposed as mutation must have a function permission
    -- configured for the role. See Note [Function Permissions]
    guard
      $
      -- when function permissions are inferred, we don't expose the
      -- mutation functions for non-admin roles. See Note [Function Permissions]

      -- when function permissions are inferred, we don't expose the
      -- mutation functions for non-admin roles. See Note [Function Permissions]

      -- when function permissions are inferred, we don't expose the
      -- mutation functions for non-admin roles. See Note [Function Permissions]
      roleName
      == adminRoleName
      || case HashMap.lookup roleName (_fiPermissions functionInfo) of
        Just (FAAllowed _) -> True
        _ -> False
    lift $ mkRFs MDBR $ buildFunctionMutationFields mkRootFieldName functionName functionInfo targetTableName
  pure $ concat $ tableMutations <> catMaybes functionMutations
  where
    mkRFs :: forall a db remote action raw. (a -> db b) -> SchemaT r m [FieldParser a] -> SchemaT r m [FieldParser (RootField db remote action raw)]
    mkRFs = mkRootFields sourceName sourceConfig queryTagsConfig
    sourceName = _siName sourceInfo
    sourceConfig = _siConfiguration sourceInfo
    queryTagsConfig = _siQueryTagsConfig sourceInfo

----------------------------------------------------------------
-- Building root parser from fields

-- | Prepare the parser for query-type GraphQL requests, but with introspection
--   for queries, mutations and subscriptions built in.
buildQueryParser ::
  forall m.
  (MonadMemoize m, MonadError QErr m) =>
  [P.FieldParser (NamespacedField (QueryRootField UnpreparedValue))] ->
  [P.FieldParser (G.SchemaIntrospection -> QueryRootField UnpreparedValue)] ->
  [(RemoteSchemaName, P.FieldParser (NamespacedField (RemoteSchemaRootField (RemoteRelationshipField UnpreparedValue) RemoteSchemaVariable)))] ->
  [P.FieldParser (QueryRootField UnpreparedValue)] ->
  Maybe (Parser 'Output (RootFieldMap (MutationRootField UnpreparedValue))) ->
  Maybe (Parser 'Output (RootFieldMap (QueryRootField UnpreparedValue))) ->
  m (Parser 'Output (RootFieldMap (QueryRootField UnpreparedValue)))
buildQueryParser sourceQueryFields apolloFederationFields remoteQueryFields actionQueryFields mutationParser subscriptionParser = do
  -- This method is aware of our rudimentary support for Apollo federation.
  -- Apollo federation adds two fields, `_service` and `_entities`. The
  -- `_service` field parser is a selection set that contains an `sdl` field.
  -- The `sdl` field, exposes a _serialized_ introspection of the schema. So in
  -- that sense it is similar to the `__type` and `__schema` introspection
  -- fields. However, a few things must be excluded from this introspection
  -- data, notably the Apollo federation fields `_service` and `_entities`
  -- themselves. So in this method we build a version of the introspection for
  -- Apollo federation purposes.
  let partialApolloQueryFP = sourceQueryFields <> fmap (fmap NotNamespaced) actionQueryFields <> fmap (\(n, rf) -> fmap (fmap (RFRemote n)) rf) remoteQueryFields
  basicQueryPForApollo <- queryRootFromFields partialApolloQueryFP
  let buildApolloIntrospection buildQRF = do
        partialSchema <-
          parseBuildIntrospectionSchema
            (P.parserType basicQueryPForApollo)
            (P.parserType <$> mutationParser)
            (P.parserType <$> subscriptionParser)
        pure $ NotNamespaced $ buildQRF $ convertToSchemaIntrospection partialSchema
      apolloFederationFieldsWithIntrospection :: [P.FieldParser (NamespacedField (QueryRootField UnpreparedValue))]
      apolloFederationFieldsWithIntrospection = apolloFederationFields <&> (`P.bindField` buildApolloIntrospection)
      allQueryFields = partialApolloQueryFP <> apolloFederationFieldsWithIntrospection
  queryWithIntrospectionHelper allQueryFields mutationParser subscriptionParser

-- | Builds a @Schema@ at query parsing time
parseBuildIntrospectionSchema ::
  P.Type 'Output ->
  Maybe (P.Type 'Output) ->
  Maybe (P.Type 'Output) ->
  P.Parse Schema
parseBuildIntrospectionSchema q m s =
  buildIntrospectionSchema q m s `onLeft` (P.parseErrorWith P.ConflictingDefinitionsError . toErrorValue)

queryWithIntrospectionHelper ::
  forall m.
  (MonadMemoize m, MonadError QErr m) =>
  [P.FieldParser (NamespacedField (QueryRootField UnpreparedValue))] ->
  Maybe (Parser 'Output (RootFieldMap (MutationRootField UnpreparedValue))) ->
  Maybe (Parser 'Output (RootFieldMap (QueryRootField UnpreparedValue))) ->
  m (Parser 'Output (RootFieldMap (QueryRootField UnpreparedValue)))
queryWithIntrospectionHelper basicQueryFP mutationP subscriptionP = do
  let -- Per the GraphQL spec:
      --  * "The query root operation type must be provided and must be an Object type." (§3.2.1)
      --  * "An Object type must define one or more fields." (§3.6, type validation)
      -- Those two requirements cannot both be met when a service is mutations-only, and does not
      -- provide any query. In such a case, to meet both of those, we introduce a placeholder query
      -- in the schema.
      placeholderText = "There are no queries available to the current role. Either there are no sources or remote schemas configured, or the current role doesn't have the required permissions." :: Text
      placeholderField = NotNamespaced (RFRaw . TypenameResult $ encJFromJValue placeholderText) <$ P.selection_ Name._no_queries_available (Just $ G.Description placeholderText) P.string
      fixedQueryFP = if null basicQueryFP then [placeholderField] else basicQueryFP
  basicQueryP <- queryRootFromFields fixedQueryFP
  let buildIntrospectionResponse printResponseFromSchema =
        NotNamespaced
          . RFRaw
          . SchemaIntrospection
          . printResponseFromSchema
          <$> parseBuildIntrospectionSchema
            (P.parserType basicQueryP)
            (P.parserType <$> mutationP)
            (P.parserType <$> subscriptionP)
      introspection = [schema, typeIntrospection] <&> (`P.bindField` buildIntrospectionResponse)
      {-# INLINE introspection #-}
      partialQueryFields = fixedQueryFP ++ introspection
  safeSelectionSet queryRoot Nothing partialQueryFields <&> fmap (flattenNamespaces . fmap typenameToNamespacedRawRF)

queryRootFromFields ::
  forall m.
  (MonadError QErr m) =>
  [P.FieldParser (NamespacedField (QueryRootField UnpreparedValue))] ->
  m (Parser 'Output (RootFieldMap (QueryRootField UnpreparedValue)))
queryRootFromFields fps =
  safeSelectionSet queryRoot Nothing fps <&> fmap (flattenNamespaces . fmap typenameToNamespacedRawRF)

buildMutationParser ::
  forall m.
  (MonadMemoize m, MonadError QErr m) =>
  [P.FieldParser (NamespacedField (MutationRootField UnpreparedValue))] ->
  [(RemoteSchemaName, P.FieldParser (NamespacedField (RemoteSchemaRootField (RemoteRelationshipField UnpreparedValue) RemoteSchemaVariable)))] ->
  [P.FieldParser (MutationRootField UnpreparedValue)] ->
  m (Maybe (Parser 'Output (RootFieldMap (MutationRootField UnpreparedValue))))
buildMutationParser mutationFields remoteFields actionFields = do
  let mutationFieldsParser =
        mutationFields
          <> ((\(n, rf) -> fmap (fmap (RFRemote n)) rf) <$> remoteFields)
          <> (fmap NotNamespaced <$> actionFields)
  whenMaybe (not $ null mutationFieldsParser)
    $ safeSelectionSet mutationRoot (Just $ G.Description "mutation root") mutationFieldsParser
    <&> fmap (flattenNamespaces . fmap typenameToNamespacedRawRF)

-- | Prepare the parser for subscriptions. Every postgres query field is
-- exposed as a subscription along with fields to get the status of
-- asynchronous actions.
buildSubscriptionParser ::
  forall m.
  (MonadMemoize m, MonadError QErr m) =>
  [P.FieldParser (NamespacedField (QueryRootField UnpreparedValue))] ->
  [(RemoteSchemaName, P.FieldParser (NamespacedField (RemoteSchemaRootField (RemoteRelationshipField UnpreparedValue) RemoteSchemaVariable)))] ->
  [P.FieldParser (QueryRootField UnpreparedValue)] ->
  m (Maybe (Parser 'Output (RootFieldMap (QueryRootField UnpreparedValue))))
buildSubscriptionParser sourceSubscriptionFields remoteSubscriptionFields actionFields = do
  let subscriptionFields =
        sourceSubscriptionFields
          <> fmap (\(n, rf) -> fmap (fmap (RFRemote n)) rf) remoteSubscriptionFields
          <> (fmap NotNamespaced <$> actionFields)
  whenMaybe (not $ null subscriptionFields)
    $ safeSelectionSet subscriptionRoot Nothing subscriptionFields
    <&> fmap (flattenNamespaces . fmap typenameToNamespacedRawRF)

-------------------------------------------------------------------------------
-- Local helpers

-- | Calls 'P.safeSelectionSet', and rethrows any error as a 'QErr'.
safeSelectionSet ::
  forall n a.
  (QErrM n) =>
  G.Name ->
  Maybe G.Description ->
  [FieldParser a] ->
  n (Parser 'Output (InsOrdHashMap.InsOrdHashMap G.Name (P.ParsedSelection a)))
safeSelectionSet name description fields =
  P.safeSelectionSet name description fields `onLeft` (throw500 . fromErrorMessage)

-- | Apply a source's customization options to a list of its fields.
customizeFields ::
  forall f db remote action.
  (Functor f) =>
  ResolvedSourceCustomization ->
  MkTypename ->
  f [FieldParser (RootField db remote action RFRawPayload)] ->
  f [FieldParser (NamespacedField (RootField db remote action RFRawPayload))]
customizeFields ResolvedSourceCustomization {..} =
  fmap . customizeNamespace _rscRootNamespace (const typenameToRawRF)

-- | All the 'BackendSchema' methods produce something of the form @m
-- [FieldParser a]@, where @a@ is something specific to what is being parsed
-- by the given method.
--
-- In order to build the complete schema these must be
-- homogenised and be annotated with query-tag data, which this function makes
-- easy.
-- This function converts a single field parser. @mkRootFields@ transforms a
-- list of field parsers.
mkRootField ::
  forall b a db remote action raw.
  (HasTag b) =>
  SourceName ->
  SourceConfig b ->
  Maybe QueryTagsConfig ->
  (a -> db b) ->
  FieldParser a ->
  FieldParser (RootField db remote action raw)
mkRootField sourceName sourceConfig queryTagsConfig inj =
  fmap
    ( RFDB sourceName
        . AB.mkAnyBackend @b
        . SourceConfigWith sourceConfig queryTagsConfig
        . inj
    )

-- | `mkRootFields` is `mkRootField` applied on a list of `FieldParser`.
mkRootFields ::
  forall b m a db remote action raw.
  (HasTag b, Functor m) =>
  SourceName ->
  SourceConfig b ->
  Maybe QueryTagsConfig ->
  (a -> db b) ->
  m [FieldParser a] ->
  m [FieldParser (RootField db remote action raw)]
mkRootFields sourceName sourceConfig queryTagsConfig inj =
  fmap
    ( map
        (mkRootField sourceName sourceConfig queryTagsConfig inj)
    )

takeExposedAs :: FunctionExposedAs -> FunctionCache b -> FunctionCache b
takeExposedAs x = HashMap.filter ((== x) . _fiExposedAs)

subscriptionRoot :: G.Name
subscriptionRoot = Name._subscription_root

mutationRoot :: G.Name
mutationRoot = Name._mutation_root

queryRoot :: G.Name
queryRoot = Name._query_root

finalizeParser :: Parser 'Output a -> ParserFn a
finalizeParser parser = P.toQErr . P.runParse . P.runParser parser

-- | Extract the top-level field names from a query root parser's output type,
-- for storage in 'GQLContext' and use in conflict detection ('checkConflictingNode').
-- Returns @[]@ if the type isn't a named object, which shouldn't happen for a
-- well-formed query root but is handled gracefully.
queryRootFieldNamesOf :: P.Parser 'Output a -> [G.Name]
queryRootFieldNamesOf p = case P.parserType p of
  P.TNamed _ (P.Definition _ _ _ _ (P.TIObject oi)) -> map P.dName (P.oiFields oi)
  _ -> []

throwOnConflictingDefinitions :: (QErrM m) => Either P.ConflictingDefinitions a -> m a
throwOnConflictingDefinitions = either (throw500 . fromErrorMessage . toErrorValue) pure

typenameToNamespacedRawRF ::
  P.ParsedSelection (NamespacedField (RootField db remote action RFRawPayload)) ->
  NamespacedField (RootField db remote action RFRawPayload)
typenameToNamespacedRawRF = P.handleTypename $ NotNamespaced . RFRaw . TypenameResult . encJFromJValue . toTxt

typenameToRawRF ::
  P.ParsedSelection (RootField db remote action RFRawPayload) ->
  RootField db remote action RFRawPayload
typenameToRawRF = P.handleTypename $ RFRaw . TypenameResult . encJFromJValue . toTxt
