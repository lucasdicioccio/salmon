{-# LANGUAGE DeriveGeneric #-}

{- | The guest half of "Test.CronTaskVmSpec" (Layer 3, projectz feature
@ecc9bd66@): a 'Cron.crontask' whose job leaves a trace, so a test can ask a
real cron daemon whether the entry salmon wrote actually fires.

The graph, bottom to top:

> shared-directory STATE
>   <- file-contents STATE/job.sh
>        <- crontask /etc/cron.d/salmon-NAME    (every minute, as USER: /bin/sh STATE/job.sh)

The job appends one line to @STATE\/fires@ each time it runs: the epoch
seconds it ran at and the user it ran as (@id -un@). The script is run by
@\/bin\/sh@, so it needs no mode bit, and its @%@ (in @date +%s@) is in the
script, not on the cron line, where cron would turn it into a newline.

@down@ removes the cron entry and the script; the state directory is a
'FS.sharedDir' and @fires@ is not declared, so both are left (the test reads
@fires@ after @down@ to see that the job stopped). Nothing here is secret.
-}
module SreBox.CronFires (
    Spec (..),
    defaultSpec,
    scriptPath,
    firesPath,
    renderScript,
    cronTask,
    cronFires,
) where

import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.FilePath ((</>))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.CronTask as Cron
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Track (Track (..))

data Spec = Spec
    { specName :: Text
    -- ^ the entry is @\/etc\/cron.d\/salmon-NAME@ ('Cron.cronPath')
    , specStateDir :: FilePath
    -- ^ the script and the @fires@ log
    , specUser :: Text
    -- ^ the user column of the cron line
    }
    deriving (Eq, Show, Generic)

instance Aeson.ToJSON Spec
instance Aeson.FromJSON Spec

-- | State in @\/run\/NAME@ (a tmpfs on a guest), run as root.
defaultSpec :: Text -> Spec
defaultSpec name =
    Spec
        { specName = name
        , specStateDir = "/run" </> Text.unpack name
        , specUser = "root"
        }

scriptPath, firesPath :: Spec -> FilePath
scriptPath s = s.specStateDir </> "job.sh"
firesPath s = s.specStateDir </> "fires"

renderScript :: Spec -> Text
renderScript s =
    Text.unlines
        [ "#!/bin/sh"
        , "# the job of salmon's cron-fires test"
        , "echo \"$(date +%s) $(id -un)\" >> " <> Text.pack (firesPath s)
        ]

cronTask :: Spec -> Cron.CronTask
cronTask s =
    Cron.CronTask
        { Cron.name = s.specName
        , Cron.user = s.specUser
        , Cron.schedule = Cron.everyMinute
        , Cron.command = "/bin/sh"
        , Cron.commandArgs = [Text.pack (scriptPath s)]
        }

cronFires :: Spec -> Op
cronFires s = Cron.crontask (Track (const script)) (cronTask s)
  where
    script = FS.filecontentsInSharedDir (FS.FileContents (scriptPath s) (renderScript s))
