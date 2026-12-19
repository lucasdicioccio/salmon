{-# LANGUAGE LambdaCase #-}

{- | A "Salmon.Builtin.Nodes.Systemd" declaration as a
"Salmon.Builtin.Nodes.SalmonInit" service: what lets a recipe that declares
a unit with 'Systemd.systemdService' run the same process under salmon-init
(@specs\/salmon-as-init.md@, "A recipe ports from systemd to salmon-init by
swapping one node") without writing its 'Protocol.Spawn' by hand.

It is a pure function of the declaration, and opt-in: nothing in
"Salmon.Builtin.Nodes.Systemd" changes, and a declaration that is not
converted renders the unit file it always did. A converted declaration is
given to 'SalmonInit.service' like any 'SalmonInit.Service':

@
case FromSystemd.fromConfig config of
    Left refusals -> ... -- 'describeRefusal' each
    Right c -> SalmonInit.service reporter client c.converted_service
@

= What each part of a declaration becomes

Every field is either __mapped__ (the process PID 1 starts is the one
systemd would start, as far as the field goes), __reported__ (it has no
equivalent under salmon-init, and what happens instead is one 'Difference'
in 'converted_differences' and one line of the node's @notes@), or
__refused__ (a 'Refusal': the conversion would start a different process,
or run it with less confinement, than the unit file does). Nothing is
dropped without one or the other.

__Mapped__:

* @config_scope = 'Systemd.System'@: PID 1 is root, as the system manager.
* @config_target = NAME.service@ (or a bare @NAME@): the slot @NAME@, and so
  the node's 'Salmon.Op.Ref.Ref' (@salmon-init:NAME@, not the unit's).
  'fromService' takes a slot instead, for a unit name that is not one.
* @Type=simple@: started means spawned, PID 1's only kind.
* @User=@, @Group=@: 'Protocol.spawn_user', 'Protocol.spawn_group';
  supplementary groups are @initgroups(3)@'s, as systemd's.
* @UMask=@: 'Protocol.spawn_umask'.
* @ExecStart=@: 'Protocol.spawn_argv', the path then the arguments, each
  one word as systemd reads 'Systemd.quoteArg''s quoting back.
* @WorkingDirectory=@: 'Protocol.spawn_cwd'.
* systemd's stop, for a unit that sets none of @KillSignal=@,
  @TimeoutStopSec=@, @SendSIGKILL=@: 'Daemon.Stop' with @SIGTERM@ and
  'stopGrace' (90 s), then @SIGKILL@.

__Reported__ (a 'Difference' each, in 'converted_differences', and as
@differs from systemd: ...@ lines in the service's 'service_notes'):

* 'NoUnitFile': 'Systemd.config_unit_dir' is not used.
* 'DescriptionUnused': @Description=@; @help@ names the slot.
* 'AfterUnused': @After=@; order is the graph's edges.
* 'WantedByUnused': @WantedBy=@; a declared node is started, there are no targets.
* 'RestartBySupervision': @Restart=on-failure@. PID 1 never restarts; the
  node's 'Salmon.Op.Supervision.Supervision' does, and its default
  ('Salmon.Op.Supervision.OnFailure') restarts on a non-zero exit or a
  signal and not on exit 0, as systemd's @on-failure@. systemd's
  @RestartSec=@ and start limit do not apply; PID 1's backoff and the
  policy's delays do.
* 'StopSignalsGroup': @KillMode=process@. A stop signals the slot's process
  group (PID 1 starts each service in its own session), not only the main
  process.
* 'EnvironmentNotReproduced': no 'Protocol.spawn_env', so the child gets
  PID 1's environment: not systemd's @PATH@, no @HOME@, @USER@, @LOGNAME@,
  @SHELL@ for @User=@, no @LANG@, @INVOCATION_ID@, @JOURNAL_STREAM@. Set
  'Protocol.spawn_env' (with an 'SalmonInit.EnvKey') on the result to give one.
* 'OutputToLogFile': stdout and stderr go to @\/run\/salmon-init\/log\/SLOT@,
  not the journal. stdin is @\/dev\/null@ under both.

__Refused__ (a 'Refusal' each; all are listed, not only the first):

* 'UserScope': a 'Systemd.User' unit runs as the user manager's account,
  which the declaration does not name.
* 'NotASlot': the unit name without @.service@ is not @[a-z0-9_-]{1,32}@,
  or is @console@ or @supervisor@.
* 'BadExecPath': not absolute (PID 1 does not search @PATH@; this also
  refuses systemd's @-@, @\@@, @+@, @!@, @:@ prefixes), or holding
  whitespace, a quote, a backslash, @$@, @%@ or a line break, which
  'Systemd.render_service' writes unquoted.
* 'BadExecArg': an argument holding @$@ or @%@ (an environment variable or
  a specifier: systemd substitutes them inside quotes too, PID 1 never),
  empty (systemd drops it), a lone @;@ (a separator to systemd), or
  holding a line break or NUL.
* 'EmptyAccount', 'NumericAccount': @User=@\/@Group=@ empty, or a number
  (systemd reads an id, PID 1 resolves names only).
* 'BadUMask': not an octal mode from 0 to @0777@.
* 'BadWorkingDirectory': not absolute (systemd's @~@ and @-@ prefixes
  included), or holding a @%@ specifier or a line break.
* 'Sandboxed': any 'Systemd.Hardening' directive that differs from
  'Systemd.noHardening', one refusal per directive. PID 1 makes no
  namespace, so the service would run with less confinement than declared.

= Notes, shorthand, and switching

The converted service's @notes@ are a hand-written spawn's (argv, cwd,
account, umask) followed by one line per 'Difference' ('differenceNotes'):
deterministic, the same for the same declaration, and naming directives and
units only. So the node's representative differs from that of a
'SalmonInit.defaultService' of the same spawn: switching a running node
between a converted and a hand-written declaration restarts its service once.
'service_shorthand' is left 'Nothing' (the default @salmon-init-service@):
nothing in a 'Systemd.Config' names a node; a caller may set one.

The files 'Systemd.systemdServiceWatching' watches are an argument of that
node, not of the declaration: they are not seen here, and a
'SalmonInit.service' restarts on a changed representative only. 'service_envKey'
is 'Nothing' (there is no environment to fingerprint).

Every 'Difference' is reported whatever the declaration, since every
'Systemd.Service' says @Restart=on-failure@ and @KillMode=process@; the list
is in a fixed order ('differences').

Refusal and difference text is public, like @notes@: it names directives,
the slot, the path and an argument's /position/, never an argument's
content.
-}
module Salmon.Builtin.Nodes.SalmonInit.FromSystemd (
    -- * Converting
    Converted (..),
    fromConfig,
    fromService,
    slotOfUnit,
    stopGrace,

    -- * What is refused
    Refusal (..),
    describeRefusal,

    -- * What runs differently
    Difference (..),
    describeDifference,
    differences,
    differenceNotes,
) where

import Data.Char (isDigit, isOctDigit)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Posix.Signals (sigTERM)

import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import Salmon.Builtin.Nodes.SalmonInit (Service (..))
import Salmon.Builtin.Nodes.SalmonInit.Protocol (Slot, Spawn (..), reservedSlots, validSlotName)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))
import Salmon.Op.Supervision (Micros, seconds)

-- | A declaration that converts, and what runs differently from its unit.
data Converted = Converted
    { converted_service :: !Service
    , converted_differences :: ![Difference]
    }

-- | Why a declaration does not convert. Each names the directive.
data Refusal
    = -- | A 'Systemd.User' unit: run as the user manager's account.
      UserScope
    | -- | The unit name does not give a slot (the unit name as declared).
      NotASlot !Systemd.UnitTarget
    | -- | @ExecStart=@'s path (as declared): not absolute, or holding
      -- whitespace, a quote, a backslash, @$@, @%@ or a line break, which
      -- systemd would read as something else than this one word.
      BadExecPath !FilePath
    | {- | @ExecStart=@'s argument at this position (1 is the first after
      the path) is one systemd would not pass as written: it holds @$@ or
      @%@ (an environment variable or a specifier, substituted inside quotes
      too), is empty (dropped), is a lone @;@ (a command separator), or
      holds a line break or NUL.
      -}
      BadExecArg !Int
    | -- | @User=@ or @Group=@ (the directive) is empty: name the account.
      EmptyAccount !Text
    | -- | @User=@ or @Group=@ (the directive) is a number, which systemd
      -- reads as an id and PID 1 would look up as a name.
      NumericAccount !Text
    | -- | @UMask=@ is not an octal mode from 0 to 0777 (as declared).
      BadUMask !Systemd.UMask
    | -- | @WorkingDirectory=@ (as declared) is not an absolute path, or
      -- holds a @%@ specifier or a line break.
      BadWorkingDirectory !FilePath
    | -- | A sandboxing directive is set (its name, e.g. @ProtectSystem=@).
      Sandboxed !Text
    deriving (Show, Eq)

describeRefusal :: Refusal -> Text
describeRefusal = \case
    UserScope -> "a user-scope unit runs as the user manager's account, which the declaration does not name"
    NotASlot u -> "the unit " <> u <> " does not name a salmon-init slot ([a-z0-9_-]{1,32}, not console or supervisor): give one"
    BadExecPath p -> "ExecStart= path " <> Text.pack p <> " is not one absolute word as systemd reads it (PID 1 does not search PATH)"
    BadExecArg n -> "ExecStart= argument " <> Text.pack (show n) <> " is one systemd substitutes ($, %), drops (empty), splits on (;) or cannot hold (line break, NUL)"
    EmptyAccount d -> d <> "= is empty: name the account"
    NumericAccount d -> d <> "= is a number: PID 1 resolves names only"
    BadUMask m -> "UMask=" <> m <> " is not an octal mode from 0 to 0777"
    BadWorkingDirectory p -> "WorkingDirectory=" <> Text.pack p <> " is not an absolute path without a % specifier"
    Sandboxed d -> d <> " is set: salmon-init makes no namespace, the service would run unconfined"

{- | What runs differently under salmon-init than under the unit file, for a
declaration that converts. Not refused: each is either no change in what the
process does, or one a supervision policy already covers; but each is a
change, so it is said.
-}
data Difference
    = -- | No unit file; the unit directory is not used.
      NoUnitFile
    | -- | @Description=@ is not used; @help@ names the slot.
      DescriptionUnused
    | -- | @After=@ (this target) is not used: order is the graph's edges.
      AfterUnused !Systemd.UnitTarget
    | -- | @WantedBy=@ (this target) is not used: a declared node is started.
      WantedByUnused !Systemd.UnitTarget
    | -- | PID 1 never restarts; the node's supervision policy does.
      RestartBySupervision
    | -- | A stop signals the slot's process group, not only the main process.
      StopSignalsGroup
    | -- | The child gets PID 1's environment, not systemd's service environment.
      EnvironmentNotReproduced
    | -- | stdout and stderr go to @\/run\/salmon-init\/log\/SLOT@, not the journal.
      OutputToLogFile
    deriving (Show, Eq)

describeDifference :: Difference -> Text
describeDifference = \case
    NoUnitFile -> "no unit file is written"
    DescriptionUnused -> "Description= is not used: help names the slot"
    AfterUnused t -> "After=" <> t <> " is not used: order is the graph's edges"
    WantedByUnused t -> "WantedBy=" <> t <> " is not used: the node is started because it is declared"
    RestartBySupervision ->
        "Restart=on-failure: PID 1 never restarts; the node's supervision policy does (its default, on-failure, restarts on a non-zero exit or a signal, not on exit 0), with PID 1's backoff instead of RestartSec= and the start limit"
    StopSignalsGroup -> "KillMode=process: a stop signals the slot's process group, not only the main process"
    EnvironmentNotReproduced ->
        "the service environment is PID 1's: systemd's PATH, HOME, USER, LOGNAME, SHELL, LANG, INVOCATION_ID and JOURNAL_STREAM are not set"
    OutputToLogFile -> "stdout and stderr go to /run/salmon-init/log/<slot>, not the journal"

{- | systemd's stop for a unit that sets no @TimeoutStopSec=@: its
@DefaultTimeoutStopSec=@, 90 seconds as shipped, between @SIGTERM@ and
@SIGKILL@. A manager configured otherwise is not read.
-}
stopGrace :: Micros
stopGrace = seconds 90

{- | The slot of a unit name: @NAME.service@ (or a bare @NAME@) gives @NAME@
when that is a slot name and not one of PID 1's own.
-}
slotOfUnit :: Systemd.UnitTarget -> Either Refusal Slot
slotOfUnit u
    | validSlotName name && name `notElem` reservedSlots = Right name
    | otherwise = Left (NotASlot u)
  where
    name = maybe u id (Text.stripSuffix ".service" u)

{- | A whole declaration: the 'Systemd.Config' given to
'Systemd.systemdService'. The slot is 'slotOfUnit' of the unit name.
Every refusal is listed, not only the first.
-}
fromConfig :: Systemd.Config -> Either (NonEmpty Refusal) Converted
fromConfig c =
    case (nonEmpty refusals, slotOfUnit c.config_target) of
        (Nothing, Right slot) -> Right (withNotes (withUnit (convert slot c.config_service)))
        (Just rs, _) -> Left rs
        (Nothing, Left r) -> Left (pure r) -- counted in 'refusals' already
  where
    refusals =
        [UserScope | Systemd.User <- [c.config_scope]]
            <> either pure (const []) (slotOfUnit c.config_target)
            <> serviceRefusals c.config_service
    withUnit conv =
        conv
            { converted_differences =
                [NoUnitFile, DescriptionUnused, AfterUnused c.config_unit.unit_after]
                    <> conv.converted_differences
                    <> [WantedByUnused c.config_install.install_wantedBy]
            }

{- | One 'Systemd.Service' as the service of this slot, read as a
'Systemd.System' unit (the only scope whose unit file says @User=@ and
@Group=@). Every refusal is listed, not only the first.
-}
fromService :: Slot -> Systemd.Service -> Either (NonEmpty Refusal) Converted
fromService slot s =
    maybe (Right (withNotes (convert slot s))) Left (nonEmpty (serviceRefusals s))

{- | The differences as the service's 'service_notes', one line each, in
their order: @differs from systemd: @ then 'describeDifference'.
-}
withNotes :: Converted -> Converted
withNotes c =
    c{converted_service = c.converted_service{service_notes = differenceNotes c.converted_differences}}

-- | The 'service_notes' of a conversion with these differences.
differenceNotes :: [Difference] -> [Text]
differenceNotes = map (("differs from systemd: " <>) . describeDifference)

-- | The conversion of a service 'serviceRefusals' found nothing wrong with.
convert :: Slot -> Systemd.Service -> Converted
convert slot s =
    Converted
        { converted_service =
            Service
                { service_spawn =
                    Spawn
                        { spawn_slot = slot
                        , spawn_argv = Text.pack s.service_execStart.start_path : s.service_execStart.start_args
                        , spawn_env = Nothing
                        , spawn_cwd = Just (Text.pack s.service_working_dir)
                        , spawn_user = Just (User s.service_user)
                        , spawn_group = Just (Group s.service_group)
                        , spawn_umask = parseUMask s.service_umask
                        }
                , service_stop = Daemon.Stop sigTERM stopGrace
                , service_envKey = Nothing
                , service_shorthand = Nothing
                , service_notes = []
                }
        , converted_differences = differences s
        }

serviceRefusals :: Systemd.Service -> [Refusal]
serviceRefusals s =
    concat
        [ [BadExecPath path | not (goodPath path)]
        , [BadExecArg n | (n, a) <- zip [1 ..] s.service_execStart.start_args, not (goodArg a)]
        , account "User" s.service_user
        , account "Group" s.service_group
        , [BadUMask s.service_umask | not (isJust (parseUMask s.service_umask))]
        , [BadWorkingDirectory s.service_working_dir | not (goodDir s.service_working_dir)]
        , map Sandboxed (sandboxing s.service_hardening)
        ]
  where
    path = s.service_execStart.start_path

{- | What runs differently for this service, in a fixed order. The same for
every 'Systemd.Service' today, since its restart and kill mode have one
constructor each; written as a function of it so a new constructor has to
be placed here.
-}
differences :: Systemd.Service -> [Difference]
differences s =
    [ case s.service_restart of Systemd.OnFailure -> RestartBySupervision
    , case s.service_killmode of Systemd.Process -> StopSignalsGroup
    , EnvironmentNotReproduced
    , OutputToLogFile
    ]

-- | One absolute word, as 'Systemd.render_service' writes it (unquoted).
goodPath :: FilePath -> Bool
goodPath p = case p of
    '/' : _ -> not (any (`elem` (" \t\"'$`\\%\n\r\0" :: String)) p)
    _ -> False

-- | A word systemd hands over as declared once 'Systemd.quoteArg' wrote it.
goodArg :: Text -> Bool
goodArg a =
    not (Text.null a)
        && a /= ";"
        && not (Text.any (`elem` ("$%\n\r\0" :: String)) a)

goodDir :: FilePath -> Bool
goodDir d = case d of
    '/' : _ -> not (any (`elem` ("%\n\r\0" :: String)) d)
    _ -> False

account :: Text -> Text -> [Refusal]
account directive name
    | Text.null name = [EmptyAccount directive]
    | Text.all isDigit name = [NumericAccount directive]
    | otherwise = []

-- | Octal digits, at most 0o777 (what the protocol carries).
parseUMask :: Text -> Maybe Int
parseUMask t
    | Text.null t || Text.length t > 4 || not (Text.all isOctDigit t) = Nothing
    | n > 0o777 = Nothing
    | otherwise = Just n
  where
    n = Text.foldl' (\acc c -> acc * 8 + (fromEnum c - fromEnum '0')) 0 t

-- | The directives of a 'Systemd.Hardening' that differ from 'Systemd.noHardening'.
sandboxing :: Systemd.Hardening -> [Text]
sandboxing h =
    concat
        [ ["ProtectSystem=" | isJust h.harden_protect_system]
        , ["ProtectHome=" | h.harden_protect_home]
        , ["PrivateTmp=" | h.harden_private_tmp]
        , ["NoNewPrivileges=" | h.harden_no_new_privileges]
        , ["ReadWritePaths=" | not (null h.harden_read_write_paths)]
        , ["BindReadOnlyPaths=" | not (null h.harden_bind_read_only_paths)]
        , ["CapabilityBoundingSet=" | isJust h.harden_capability_bounding_set]
        , ["RestrictAddressFamilies=" | not (null h.harden_restrict_address_families)]
        , ["ProtectHostname=" | h.harden_protect_hostname]
        , ["PrivateIPC=" | h.harden_private_ipc]
        , ["PrivateNetwork=" | h.harden_private_network]
        , ["NetworkNamespacePath=" | isJust h.harden_network_namespace_path]
        ]
