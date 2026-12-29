module Main (main) where

import System.Environment (lookupEnv, setEnv)
import Test.Tasty (defaultMain, testGroup)

import qualified Test.AcmeMicrodnsSpec as AcmeMicrodnsSpec
import qualified Test.GeneratedSiteSpec as GeneratedSiteSpec
import qualified Test.KitchenSinkEdgeSpec as KitchenSinkEdgeSpec
import qualified Test.KitchenSinkMultiSitesSpec as KitchenSinkMultiSitesSpec
import qualified Test.PublicSitesSpec as PublicSitesSpec
import qualified Test.SiteRebuildSpec as SiteRebuildSpec
import qualified Test.TunnelledAppSpec as TunnelledAppSpec
import qualified Test.NetbirdControlPlaneSpec as NetbirdControlPlaneSpec
import qualified Test.PgTurretSpec as PgTurretSpec
import qualified Test.TunnelEdgeSpec as TunnelEdgeSpec
import qualified Test.TunnelHostFollowSpec as TunnelHostFollowSpec
import qualified Test.TunnelHostFollowEdgeSpec as TunnelHostFollowEdgeSpec
import qualified Test.TunnelHostFollowRegistriesSpec as TunnelHostFollowRegistriesSpec
import qualified Test.TunnelHostFollowGitSshSpec as TunnelHostFollowGitSshSpec
import qualified Test.TunnelHostFollowRealEdgeSpec as TunnelHostFollowRealEdgeSpec
import qualified Test.TunnelHostSpokeSpec as TunnelHostSpokeSpec
import qualified Test.TunnelKitJoinLayer2Spec as TunnelKitJoinLayer2Spec
import qualified Test.TunnelKitJoinServeSpec as TunnelKitJoinServeSpec
import qualified Test.TunnelKitJoinEdgeServeSpec as TunnelKitJoinEdgeServeSpec
import qualified Test.TunnelKitJoinEdgeSpec as TunnelKitJoinEdgeSpec
import qualified Test.TunnelKitJoinSpec as TunnelKitJoinSpec
import qualified Test.TunnelLayer2Spec as TunnelLayer2Spec
import qualified Test.TunnelSshDeliverySpec as TunnelSshDeliverySpec
import qualified Test.TunnelTurnupSpec as TunnelTurnupSpec
import qualified Test.TunnelTurnupSshSpec as TunnelTurnupSshSpec

{- | The suite runs its tests one at a time unless told otherwise
(@TASTY_NUM_THREADS@, or @-j@ on the command line, which wins).

It is a fraction of a second of Layer 0 either way, and in parallel it hung:
with "Test.NetbirdControlPlaneSpec" in it, between one run in six and one in
two never finished under GHC 9.10.3, every test thread
@BlockedOnBlackHole@. The threads were each folding one shared
'Salmon.Builtin.Extension.Op' ('Salmon.Op.Dag.foldDag'); the one that owned
a node's @ref@ thunk was blocked in @mkRef@'s @printf@ on a black hole whose
owner was itself waiting for that @ref@. That is the shape of GHC's #26324
(lost wakeups in @threadPaused@ for threads blocked on black holes, fixed on
GHC's master in September 2025), which this compiler is assumed, not shown,
to have; nothing in the tests' own code takes a lock. One test at a time,
the same binary did not hang in the runs made.
-}
main :: IO ()
main = do
    threads <- lookupEnv "TASTY_NUM_THREADS"
    case threads of
        Nothing -> setEnv "TASTY_NUM_THREADS" "1"
        Just _ -> pure ()
    defaultMain (testGroup "salmon-ops-recipes-experimental" [PgTurretSpec.tests, NetbirdControlPlaneSpec.tests, GeneratedSiteSpec.tests, AcmeMicrodnsSpec.tests, TunnelEdgeSpec.tests, TunnelTurnupSpec.tests, TunnelLayer2Spec.tests, TunnelHostSpokeSpec.tests, TunnelSshDeliverySpec.tests, TunnelTurnupSshSpec.tests, TunnelHostFollowSpec.tests, TunnelHostFollowEdgeSpec.tests, TunnelHostFollowRegistriesSpec.tests, TunnelHostFollowGitSshSpec.tests, TunnelHostFollowRealEdgeSpec.tests, TunnelKitJoinSpec.tests, TunnelKitJoinLayer2Spec.tests, TunnelKitJoinServeSpec.tests, TunnelKitJoinEdgeSpec.tests, TunnelKitJoinEdgeServeSpec.tests, KitchenSinkEdgeSpec.tests, KitchenSinkMultiSitesSpec.tests, PublicSitesSpec.tests, TunnelledAppSpec.tests, SiteRebuildSpec.tests])
