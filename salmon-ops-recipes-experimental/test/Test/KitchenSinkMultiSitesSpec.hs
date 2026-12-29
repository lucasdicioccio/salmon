{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.KitchenSinkMultiSites": the order of its unit file and
of the certificates it watches. Nothing here runs kitchen-sink or systemd.
-}
module Test.KitchenSinkMultiSitesSpec (tests) where

import KitchenSink.Engine.Config (ApiProxyConfig (..))
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (choose, counterexample, elements, forAll, testProperty)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import SreBox.KitchenSinkMultiSites
import Test.ServiceOrder (Watching (..), secondPassRestartsNothing)

tests :: TestTree
tests =
    testGroup
        "SreBox.KitchenSinkMultiSites"
        [ testProperty "the unit file is written after the certificates it watches, and a second identical apply restarts nothing" $
            forAll ((,) <$> elements [False, True] <*> choose (0, 3)) $ \(fallback, n) ->
                let stanzas = [stanza ("s" <> Text.pack (show i) <> ".example.org") | i <- [1 .. n :: Int]]
                    other = stanza "example.org"
                    setup = KitchenSinkSetup "bin" "up" (if fallback then Just other else Nothing) stanzas []
                    lastResort = [(lastResortPemPath, mkRef "openssl-selfsign" lastResortPemPath), (lastResortKeyPath, refOf (Certs.tlsKey silent ignoreTrack lastResortKey))]
                    watched = (if fallback then copies other else lastResort) <> concatMap copies stanzas
                 in counterexample (show (fallback, n)) $
                        secondPassRestartsNothing (Watching unit watched) (systemdKitchenSink silent setup)
        ]
  where
    stanza d = StanzaSetup d ("tmp/" <> Text.unpack d) (key d) (pem d) NoProxying Nothing
    key d = "tmp/" <> Text.unpack d <> "/ks.key"
    pem d = "tmp/" <> Text.unpack d <> "/ks.pem"
    copies ss = [copied (stanza_setup_pemPath ss) (pemPath ss), copied (stanza_setup_keyPath ss) (keyPath ss)]
    copied :: FilePath -> FilePath -> (FilePath, Ref)
    copied src p = (p, mkRef "file-copy" (src, p))
    refOf o = maybe (error "a node with a ref") (.extension.ref) (opAct o)
    -- only its place is asked for; the module does not export its unit
    unit = Systemd.Config Systemd.System "/etc/systemd/system" "salmon-ks-multisite.service" (Systemd.Unit "" "") service (Systemd.Install "")
    service = Systemd.Service Systemd.Simple "" "" "" (Systemd.Start "" []) Systemd.OnFailure Systemd.Process "" Systemd.noHardening
