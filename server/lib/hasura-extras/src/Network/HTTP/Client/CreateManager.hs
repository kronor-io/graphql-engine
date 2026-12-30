module Network.HTTP.Client.CreateManager
  ( mkHttpManager,
  )
where

import Control.Exception (bracket_, evaluate)
import Hasura.Prelude
import Network.Connection qualified as NC
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.Blocklisting (Blocklist, block)
import Network.HTTP.Client.DynamicTlsPermissions qualified as HTTP
import Network.HTTP.Client.Restricted qualified as Restricted
import Network.Types.Extended (TlsAllow)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | This mkHttpManager function takes a mechanism for finding the current allowlist,
-- | Thus allowing it to be coupled from any ref type such as AppStateRef.
-- | A mechanism to block IPs (both IPv4 and IPv6) has also been added to it.
--
-- NOTE: Managers share the process-wide 'sharedCACertificates' and
-- 'sharedConnectionContext', so creating additional managers (e.g. a separate
-- tenant-traffic manager) is cheap.
mkHttpManager :: IO [TlsAllow] -> Blocklist -> IO HTTP.Manager
mkHttpManager currentAllow blocklist = do
  -- Load these eagerly (once per process), rather than adding latency to the
  -- first outbound connection. The certificates come first: loading the
  -- context temporarily changes SYSTEM_CERTIFICATE_PATH.
  void $ evaluate sharedCACertificates
  void $ evaluate sharedConnectionContext
  HTTP.newManager
    $ Restricted.mkRestrictedManagerSettings
      (block blocklist)
      (Just sharedConnectionContext)
      (Just $ HTTP.dynamicTlsSettings sharedCACertificates currentAllow)

-- | The system's CA certificates, loaded once per process, and kept encoded
-- (see 'HTTP.CACertificates').
--
-- The tradeoff is that changes to the system certificates on disk are only
-- picked up on restart (previously: whenever a new manager was created).
sharedCACertificates :: HTTP.CACertificates
sharedCACertificates = unsafePerformIO HTTP.systemCACertificates
{-# NOINLINE sharedCACertificates #-}

-- | A 'NC.ConnectionContext', created once per process, rather than one for
-- the manager settings and one for the restricted connections of each manager.
--
-- It holds a certificate store, which is never consulted, since we always pass
-- explicit 'NC.TLSSettings' (see 'HTTP.dynamicTlsSettings'), but which would
-- keep the text of the system's certificates (1.3 MiB).
-- 'NC.initConnectionContext' reads the store from SYSTEM_CERTIFICATE_PATH if it
-- is set, so we point it at an empty file.
--
-- Sharing this process-wide is only safe because, in crypton-connection 0.4.1,
-- 'NC.ConnectionContext' holds nothing but an immutable certificate store. The
-- version is pinned in hasura-extras.cabal for this reason; see the comment
-- there before bumping.
sharedConnectionContext :: NC.ConnectionContext
sharedConnectionContext =
  unsafePerformIO $ withEnv "SYSTEM_CERTIFICATE_PATH" "/dev/null" NC.initConnectionContext
{-# NOINLINE sharedConnectionContext #-}

-- | Run an action with an environment variable set, restoring it afterwards.
withEnv :: String -> String -> IO a -> IO a
withEnv name value action = do
  previous <- lookupEnv name
  bracket_ (setEnv name value) (maybe (unsetEnv name) (setEnv name) previous) action
