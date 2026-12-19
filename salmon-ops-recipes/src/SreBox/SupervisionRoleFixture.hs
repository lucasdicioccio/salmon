{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

{- | A role ("Salmon.Builtin.RoleSupervisor") whose services carry declared
'Supervision' policies, for @specs\/salmon-as-init.md@ milestone 4 and
Testing 3: "a killed service comes back by its policy, a crash-looping one
parks after 'supGiveUpAfter', and the boot order is what @run tree@ printed".

Four 'SalmonInit.service' slots:

* @base@, @middle@, @top@: a long @sleep@ each, a chain (@middle@ stands on
  @base@, @top@ on @middle@), so the order they start in is fixed by the graph
  alone. @base@ and @middle@ have the default policy ('OnFailure'); @top@ has
  'Never'.
* @crasher@: @\/bin\/busybox false@ on 'OnFailure' with 'supGiveUpAfter' from
  the seed, standing on nothing, so its giving up blocks no one.

Each node's shorthand is @svc-SLOT@ rather than the builtin's
@salmon-init-service@ (the node is otherwise exactly 'SalmonInit.service'):
@run tree@ names a node's dependencies by shorthand, so with four nodes of the
same shorthand it would not say which depends on which, and @serve@'s
@gave up@ line names the node by it too.

"Test.InitReattachVmSpec"'s @PolicyBoot@ case boots it as the supervisor slot
under a real @salmon-init@. The binary is @salmon-supervision-role-fixture@
(@fixtures\/@), built static by @salmon-guest-fixtures config build --static
--target salmon-supervision-role-fixture@ (not a default target).
-}
module SreBox.SupervisionRoleFixture (
    fixtureRole,
    Seed (..),
    Spec (..),
    SlotSpec (..),
    Policy (..),
    configure,
    specFor,
    program,
    slotShorthand,
    slotSupervision,
    reportPrefix,
    renderReport,
    main',
) where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)

import Salmon.Builtin.Extension (Extension (..), Op, Track', amendNode, deps)
import Salmon.Builtin.Nodes.SalmonInit (Client, Report, defaultService, service)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.RoleSupervisor (Role, defaultRole, roleMain)
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Supervision (Restart (..), Supervision (..), defaultSupervision, supervised)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..))
import qualified Salmon.Reporter.UpDownText as UpDownText

-- | The role: every default ('defaultRole').
fixtureRole :: Role
fixtureRole = defaultRole "salmon-supervision-role-fixture"

-- | @--giveUpAfter N --seconds S@: the crasher's limit, the sleepers' sleep.
data Seed = Seed
    { giveUpAfter :: Int
    , seconds :: Int
    }
    deriving (Show, Eq, Generic)

instance ParseRecord Seed

-- | A restart policy, as the directive spells it.
data Policy = OnFailurePolicy | NeverPolicy
    deriving (Show, Eq, Generic)

instance FromJSON Policy
instance ToJSON Policy

data SlotSpec = SlotSpec
    { slotName :: Text
    , slotArgv :: [Text]
    , slotAfter :: Maybe Text
    -- ^ the slot this one stands on
    , slotRestart :: Policy
    , slotGiveUpAfter :: Maybe Int
    }
    deriving (Show, Eq, Generic)

instance FromJSON SlotSpec
instance ToJSON SlotSpec

newtype Spec = Spec {specSlots :: [SlotSpec]}
    deriving (Show, Eq, Generic)

instance FromJSON Spec
instance ToJSON Spec

-- | The four slots (see the module header).
specFor :: Int -> Int -> Spec
specFor n secs =
    Spec
        [ SlotSpec "base" sleep Nothing OnFailurePolicy Nothing
        , SlotSpec "middle" sleep (Just "base") OnFailurePolicy Nothing
        , SlotSpec "top" sleep (Just "middle") NeverPolicy Nothing
        , SlotSpec "crasher" ["/bin/busybox", "false"] Nothing OnFailurePolicy (Just n)
        ]
  where
    sleep = ["/bin/busybox", "sleep", Text.pack (show secs)]

-- | A non-positive limit or duration fails here, as a bad seed.
configure :: Configure IO Seed Spec
configure = Configure $ \s ->
    if s.giveUpAfter > 0 && s.seconds > 0
        then pure (specFor s.giveUpAfter s.seconds)
        else ioError (userError ("not a positive limit and duration: " <> show s))

-- | @svc-SLOT@.
slotShorthand :: Text -> Text
slotShorthand = ("svc-" <>)

-- | The policy a slot is declared with: 'defaultSupervision' amended.
slotSupervision :: SlotSpec -> Supervision
slotSupervision s =
    defaultSupervision
        { supRestart = case s.slotRestart of
            OnFailurePolicy -> OnFailure
            NeverPolicy -> Never
        , supGiveUpAfter = s.slotGiveUpAfter
        }

{- | Every slot under one 'Actionless' root, each standing on its 'slotAfter'
(a missing one is ignored: 'configure' never makes one).
-}
program :: Reporter Report -> Client -> Track' Spec
program r c = Track $ \spec ->
    let byName = Map.fromList [(s.slotName, s) | s <- spec.specSlots]
        opFor :: SlotSpec -> Op
        opFor s =
            let base = named s (amendNode (withPolicy s) (service r c (defaultService (P.spawn s.slotName s.slotArgv))))
             in case s.slotAfter >>= (`Map.lookup` byName) of
                    Just dep -> inject base (opFor dep)
                    Nothing -> base
     in OpGraph (deps (fmap opFor spec.specSlots)) Actionless
  where
    withPolicy :: SlotSpec -> Extension -> Extension
    withPolicy s e = e{dynamics = supervised (slotSupervision s) : e.dynamics}
    named :: SlotSpec -> Op -> Op
    named s o = case o.node of
        Actions (Act _ e) -> o{node = Actions (Act (slotShorthand s.slotName) e)}
        Actionless -> o

-- | Every line the node's reporter prints starts with it.
reportPrefix :: Text
reportPrefix = "salmon-supervision-role-fixture: node: "

-- | One line: the prefix, then the report's 'show' on one line.
renderReport :: Report -> Text
renderReport rep = reportPrefix <> Text.map (\case '\n' -> ' '; '\r' -> ' '; ch -> ch) (Text.pack (show rep))

-- | The binary's @main@.
main' :: IO ()
main' =
    roleMain
        fixtureRole
        UpDownText.reportText
        configure
        (program (ReporterM (Text.putStrLn . renderReport)))
