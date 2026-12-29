{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.PublicSites": the declaration's JSON, its
refusals, what separates one certificate authority from another, and the
order and the @down@ of the folded graph. Nothing here runs a program.
-}
module Test.PublicSitesSpec (tests) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Either (isLeft)
import Data.Functor.Identity (runIdentity)
import Data.List (isInfixOf, sort)
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (choose, counterexample, elements, forAll, listOf, property, testProperty, (.&&.), (===))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)

import qualified SreBox.AgentsExe as AgentsExe
import qualified SreBox.Experiments as Laptop
import qualified SreBox.Experiments.Names as Names
import SreBox.PublicSites
import qualified SreBox.RemoteBootstrap as Remote
import qualified SreBox.SsoFront as Sso
import SreBox.TunnelJoin (JoinDoc (..))
import qualified SreBox.WireGuardMesh as Mesh

spec :: SitesSpec
spec =
    SitesSpec
        { sites_address = "192.0.2.10"
        , sites_state_dir = "/var/lib/salmon-sites"
        , sites_run_dir = "/opt/rundir/sites"
        , sites_dns = DnsApi "lab.example.org" 65432 "/var/lib/salmon-microdns/api-cert/cert.pem" "/var/lib/salmon-microdns/secret/hmac.secret"
        , sites_projects_domain = "proj.lab.example.org"
        , sites_projects_ca = "letsencrypt-staging"
        , sites_projects = [Project "hello" (InContainer hello), Project "far" (At "10.0.0.2" 8080)]
        , sites_kitchen_sink_bin = Just "/home/me/kitchen-sink"
        , sites_kitchen_sink = [site]
        , sites_ufw = True
        , sites_tunnel = Nothing
        , sites_experiments = Nothing
        }

hub :: Hub
hub = Hub "wg-sites" "10.99.0.0/24" "10.99.0.1" 51820 [Spoke "laptop" "10.99.0.2" (Text.replicate 43 "A" <> "=")]

signIn :: SignIn
signIn = SignIn "github" "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0" (Just "Iv1.0") Nothing "/etc/example/github.client-secret" ["alice"] 9011 "10.99.0.2" 8080 Nothing Nothing Nothing

-- | Google, with its addresses in a file and a sentence for visitors.
googleSignIn :: SignIn
googleSignIn = signIn{signin_provider = "google", signin_allow = [], signin_allow_file = Just "/etc/example/google.allow", signin_message = Just "only the team signs in here", signin_private_accounts = Just True}

-- | With a tunnel and a sign-in front.
full :: SitesSpec
full = spec{sites_tunnel = Just hub, sites_projects = sites_projects spec <> [Project "private" (BehindSignIn signIn)]}

-- | With laptops that publish, the second without the sign-in if it says so.
open :: SitesSpec
open = full{sites_tunnel = Just hub{hub_spokes = hub_spokes hub <> [Spoke "desk" "10.99.0.3" (Text.replicate 43 "E" <> "=")]}, sites_experiments = Just experiments}

experiments :: Experiments
experiments =
    Experiments
        { experiments_sign_in = SharedSignIn "signin" "github" "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0" (Just "Iv1.0") Nothing "/etc/example/github.client-secret" ["alice"] Nothing 9012 (Just "only the team") (Just True)
        , experiments_laptops = [LaptopEntry "laptop" 8080 Nothing, LaptopEntry "desk" 8080 (Just True)]
        , experiments_projects = Just ["hello"]
        }

plan :: AgentsPlan
plan = AgentsPlan "/etc/example/sites.json" False agents

agents :: AgentsExe.Agents
agents =
    AgentsExe.Agents
        "agents-exe"
        "https://agents.proj.lab.example.org"
        "/opt/agents-exe"
        8377
        "www-data"
        [AgentsExe.Endpoint "main" "https://llm.example.org/v1" (Just "main") Nothing]
        [AgentsExe.Key "main" (AgentsExe.FromFile "/etc/example/llm.key")]
        [AgentsExe.Agent "chat" "answers" ["You answer."] "main" "big-model" Nothing Nothing Nothing Nothing]
        Nothing

hello :: ContainerProject
hello = ContainerProject "docker.io/example/hello@sha256:0" 80 9001 ["--name=hello"] True

site :: Site
site = Site "www.ks.lab.example.org" "/srv/www" 8444 "letsencrypt-staging"

declaration :: LC8.ByteString
declaration =
    LC8.unlines
        [ "{ \"address\": \"192.0.2.10\", \"state_dir\": \"/var/lib/salmon-sites\", \"run_dir\": \"/opt/rundir/sites\""
        , ", \"dns\": {\"zone\": \"lab.example.org\", \"port\": 65432, \"certificate\": \"/var/lib/salmon-microdns/api-cert/cert.pem\", \"secret\": \"/var/lib/salmon-microdns/secret/hmac.secret\"}"
        , ", \"projects_domain\": \"proj.lab.example.org\", \"projects_ca\": \"letsencrypt-staging\""
        , ", \"projects\":"
        , "  [ {\"name\": \"hello\", \"backend\": {\"container\": {\"image\": \"docker.io/example/hello@sha256:0\", \"port\": 80, \"loopback_port\": 9001, \"args\": [\"--name=hello\"], \"hardened\": true}}}"
        , "  , {\"name\": \"far\", \"backend\": {\"at\": {\"host\": \"10.0.0.2\", \"port\": 8080}}} ]"
        , ", \"kitchen_sink_bin\": \"/home/me/kitchen-sink\""
        , ", \"kitchen_sink\": [{\"name\": \"www.ks.lab.example.org\", \"source\": \"/srv/www\", \"port\": 8444, \"ca\": \"letsencrypt-staging\"}]"
        , ", \"ufw\": true }"
        ]

tests :: TestTree
tests =
    testGroup
        "SreBox.PublicSites"
        [ testCase "the declaration's file, and the round trip of each directive" $ do
            assertEqual "" (Right spec) (Aeson.eitherDecode declaration)
            mapM_ (\d -> assertEqual "" (Just d) (Aeson.decode (Aeson.encode d))) [Apply spec, Renew spec, Only "hello" spec, Apply full]
            let typo = Aeson.eitherDecode (LC8.pack (replaceFirst "\"ufw\"" "\"uwf\"" (LC8.unpack declaration))) :: Either String SitesSpec
            assertBool "an unknown key is refused" (either (const True) (const False) typo)
        , testCase "refusals" $ do
            assertEqual "" [] (problems spec)
            assertEqual "no site needs no kitchen-sink" [] (problems spec{sites_kitchen_sink = [], sites_kitchen_sink_bin = Nothing})
            let refused s = assertBool (show s) (not (null (problems s)))
            mapM_
                refused
                [ spec{sites_address = "192.0.2.256"}
                , spec{sites_state_dir = "state"}
                , spec{sites_projects_domain = "proj.example.net"}
                , spec{sites_projects_ca = "https://acme.example.org/"}
                , spec{sites_projects = [Project "a.b" (At "10.0.0.2" 80)]}
                , spec{sites_projects = [Project "a" (At "10.0.0.2" 80), Project "a" (At "10.0.0.3" 80)]}
                , spec{sites_projects = [Project "a" (InContainer hello{container_loopback_port = 443})]}
                , spec{sites_projects = [Project "a" (InContainer hello), Project "b" (InContainer hello)]}
                , spec{sites_kitchen_sink = [site{site_port = 9001}]}
                , spec{sites_kitchen_sink = [site{site_ca = "staging"}]}
                , spec{sites_kitchen_sink_bin = Nothing}
                , full{sites_tunnel = Just hub{hub_address = "10.98.0.1"}}
                , full{sites_tunnel = Just hub{hub_subnet = "10.99.0.0"}}
                , full{sites_tunnel = Just hub{hub_port = 53}}
                , full{sites_tunnel = Just hub{hub_interface = "wg sites"}}
                , full{sites_tunnel = Just hub{hub_spokes = [Spoke "laptop" "10.99.0.2" "not a key"]}}
                , behind signIn{signin_provider = "gitlab"}
                , behind signIn{signin_client_id = Nothing}
                , behind signIn{signin_client_secret_file = "secret"}
                , behind signIn{signin_allow = ["alice,eve"]}
                , behind signIn{signin_loopback_port = 9001}
                , behind googleSignIn{signin_allow = ["alice@example.org"]}
                , behind googleSignIn{signin_provider = "github"}
                , behind googleSignIn{signin_allow_file = Just "allow"}
                , behind googleSignIn{signin_message = Just ""}
                ]
            assertEqual "" [] (problems full)
            assertEqual "one node, nothing applied" ["public-sites-refused"] (shorthands (Apply spec{sites_address = "x"}))
        , testCase "nginx: the projects are routes, the site is passed on, an unknown name is told" $ do
            let e = edgeConfigOf spec
            assertEqual "" ["hello.proj.lab.example.org", "far.proj.lab.example.org"] (map (.route_name) e.edge_routes)
            assertEqual "" ["www.ks.lab.example.org"] (map (.passthrough_name) e.edge_passthrough)
            assertEqual "" [] (NginxEdge.validate e)
            assertBool "" ("no project" `Text.isInfixOf` NginxEdge.renderRouteTable e)
        , testCase "a certificate authority has its own certificates and its own kitchen-sink state" $ do
            let production = spec{sites_projects_ca = "letsencrypt"}
            assertBool "" (certificatePath spec /= certificatePath production)
            assertBool "" (siteStateDir spec site /= siteStateDir spec site{site_ca = "letsencrypt"})
            assertEqual "" (Just "https://acme.example.org/v2/") (directoryUrl "https://acme.example.org/v2/directory")
        , testCase "a project's container is on loopback, hardened unless declared otherwise" $ do
            let rendered c = Quadlet.renderContainer (containerOf (Project "hello" (InContainer c)) c)
            assertBool "" ("PublishPort=127.0.0.1:9001:80" `Text.isInfixOf` rendered hello)
            assertBool "" ("DropCapability=" `Text.isInfixOf` rendered hello)
            assertBool "" (not ("DropCapability=" `Text.isInfixOf` rendered hello{container_hardened = False}))
        , testCase "the site's command: no contact address, its own state" $ do
            let args = Systemd.start_args (siteStart spec site)
            assertBool "" (not (any ("ontact" `Text.isInfixOf`) args))
            assertEqual "" ["--acmeStateDir", "/var/lib/salmon-sites/sites/www.ks.lab.example.org/letsencrypt-staging"] (drop (length args - 2) args)
        , testCase "the renewal applies the certificate and nginx, no container and no site" $ do
            assertBool "" ("exec \"$$1\" run up < \"$$2\"" `Text.isInfixOf` Text.replace "\\\"" "\"" (Job.renderJobService (renewalJob spec)))
            let names = shorthands (Renew spec)
            assertBool "" ("acme-challenge" `elem` names)
            assertBool "" (not (any (`elem` names) ["podman-quadlet", "systemd-timer"]))
        , testCase "one of them alone is its own nodes" $ do
            assertBool "" ("podman-quadlet" `elem` shorthands (Only "hello" spec))
            assertBool "" (not ("acme-challenge" `elem` shorthands (Only "hello" spec)))
            assertBool "" ("systemd-service" `elem` shorthands (Only "www.ks.lab.example.org" spec))
            assertEqual "" ["public-sites-refused"] (shorthands (Only "far" spec))
        , testCase "no tunnel and no sign-in: nothing of them is rendered" $ do
            assertBool "" (not ("tunnel" `isInfixOf` LC8.unpack (Aeson.encode spec)))
            assertBool "" (not ("connect_timeout" `Text.isInfixOf` NginxEdge.renderMain (edgeConfigOf spec)))
            assertBool "" (not (any (`elem` shorthands (Apply spec)) ["public-sites-tunnel", "wireguard-mesh-host"]))
        , testCase "the hub: the spoke's address alone, no accept rule, one firewall rule, back after a boot" $ do
            host <- either (fail . show) pure (hubHost full hub)
            assertEqual "" [["10.99.0.2/32"]] (map (.link_allowed_ips) (Mesh.host_peers host))
            assertEqual "" [] (Mesh.host_input_rules host)
            assertEqual "" Nothing (Mesh.host_forwards host)
            assertBool "" ("    proxy_connect_timeout 5s;" `elem` Text.lines (NginxEdge.renderMain (edgeConfigOf full)))
            let helps d = map (.extension.help) (Map.elems (nodes d))
            assertEqual "" 1 (length (filter ("udp 192.0.2.10 port 51820" `Text.isInfixOf`) (helps (Apply full))))
            assertBool "the renewal has the hub" ("wireguard-mesh-host" `elem` shorthands (Renew full))
            assertBool "the renewal has no front" (not ("podman-quadlet" `elem` shorthands (Renew full)))
        , testCase "with a tunnel, the timer waits for the hub, the fronts and the containers; without, for nginx alone" $ do
            let before s = [n.shorthand | Just n <- map (`Map.lookup` Dag.dagNodes (dag s)) (Set.toList (reachable (dag s) timer))]
                timer = mkRef "systemd-unit" ("salmon-sites-renew.timer" :: Text)
                dag s = folded (Apply s)
            assertBool (show (before full)) (all (`elem` before full) ["wireguard-mesh-host", "podman-quadlet", "public-sites-front"])
            assertBool "" ("public-sites-front" `elem` before spec)
            assertBool "" ("podman-quadlet" `notElem` before spec)
        , testCase "experiments: the round trip, and nothing of them without" $ do
            assertEqual "" (Just (Apply open)) (Aeson.decode (Aeson.encode (Apply open)))
            assertEqual "" [] (problems open)
            let rendered s = NginxEdge.renderMain (edgeConfigOf s) <> NginxEdge.renderRouteTable (edgeConfigOf s) <> Text.unlines (shorthands (Apply s)) <> Text.pack (LC8.unpack (Aeson.encode s))
            mapM_ (\t -> assertBool (Text.unpack t) (not (t `Text.isInfixOf` rendered full) && t `Text.isInfixOf` rendered open)) ["salmon_", "auth_request", "forwards-nothing", "experiments"]
        , testCase "experiments: refusals" $ do
            let refused what x = assertBool what (not (null (problems x)))
                with f = open{sites_experiments = Just (f experiments)}
                front' f = with (\x -> x{experiments_sign_in = f (experiments_sign_in x)})
                laptops ls = with (\x -> x{experiments_laptops = ls})
            refused "no tunnel" open{sites_tunnel = Nothing}
            refused "not a spoke" (laptops [LaptopEntry "nobody" 8080 Nothing])
            refused "twice" (laptops [LaptopEntry "laptop" 8080 Nothing, LaptopEntry "laptop" 8081 Nothing])
            refused "a dash in a laptop's name" (laptops [LaptopEntry "my-laptop" 8080 Nothing]){sites_tunnel = Just hub{hub_spokes = [Spoke "my-laptop" "10.99.0.2" (Text.replicate 43 "A" <> "=")]}}
            refused "a project with a laptop's name" open{sites_projects = Project "laptop" (At "10.0.0.2" 80) : sites_projects open}
            refused "a project with an experiment's name" open{sites_projects = Project "demo-laptop" (At "10.0.0.2" 80) : sites_projects open}
            refused "a project with the sign-in's name" open{sites_projects = Project "signin" (At "10.0.0.2" 80) : sites_projects open}
            refused "a site under the cookie's domain" open{sites_kitchen_sink = [site{site_name = "www.proj.lab.example.org"}]}
            refused "a port twice" (front' (\i -> i{shared_loopback_port = 9011}))
            refused "no client id" (front' (\i -> i{shared_client_id = Nothing}))
            refused "a secret's relative path" (front' (\i -> i{shared_client_secret_file = "secret"}))
            refused "a project that is not there" (with (\x -> x{experiments_projects = Just ["nosuch"]}))
        , testCase "experiments: one sign-in with one callback, asked before each laptop's names, and a tunnel that forwards nothing" $ do
            gate <- maybe (assertFailure "no gate") pure (edgeConfigOf open).edge_gate
            assertEqual "" "signin.proj.lab.example.org" gate.gate_name
            assertEqual "" ["hello.proj.lab.example.org"] gate.gate_routes
            assertEqual
                "only the laptop that may has names without the sign-in"
                [("-laptop.proj.lab.example.org", "10.99.0.2", False), ("-desk.proj.lab.example.org", "10.99.0.3", False), ("-desk-public.proj.lab.example.org", "10.99.0.3", True)]
                [(f.family_suffix, f.family_upstream.upstream_host, f.family_open) | f <- gate.gate_families]
            let (p, f) = sharedProject experiments
                rendered = Quadlet.renderContainer (Sso.frontContainer (frontOf open p f))
            mapM_
                (\t -> assertBool (Text.unpack t) (t `Text.isInfixOf` rendered))
                ["ContainerName=signin-signin", "--redirect-url=https://signin.proj.lab.example.org/oauth2/callback", "--cookie-domain=.proj.lab.example.org", "--upstream=static://202", "--github-user=alice", "--http-address=127.0.0.1:9012"]
            assertBool "the project's own front is as it was" (Quadlet.renderContainer (Sso.frontContainer (frontOf open (Project "private" (BehindSignIn signIn)) signIn)) == Quadlet.renderContainer (Sso.frontContainer (frontOf full (Project "private" (BehindSignIn signIn)) signIn)))
            mapM_
                (\way -> assertBool (Text.unpack way) (Map.member (mkRef "nft-rule" ("experiments_wg_sites" :: Text, "forward" :: Text, way <> " \"wg-sites\" drop")) (nodes (Apply open))))
                ["iifname", "oifname"]
            assertBool "" ("podman-quadlet" `elem` shorthands (Only "signin" open))
        , testCase "a laptop's file is what salmon-publish reads" $ do
            let key = Text.replicate 43 "I" <> "="
            given <- either (assertFailure . Text.unpack) pure (laptopFile open key "desk")
            l <- either assertFailure pure (Laptop.laptopFromFile "/home/anna" (Aeson.encode given))
            assertEqual "" [] (Laptop.laptopProblems l)
            assertEqual "" ("desk", "proj.lab.example.org", "10.99.0.3", "192.0.2.10:51820") (Laptop.laptop_name l, Laptop.laptop_domain l, l.laptop_join.join_address, l.laptop_join.join_endpoint)
            assertBool "" (isLeft (laptopFile open key "private") && isLeft (laptopFile full key "laptop") && isLeft (laptopFile open "x" "desk"))
        , testCase "what a laptop says it publishes counts only for its own names" $ do
            let said names = Aeson.encode [Aeson.object ["name" Aeson..= (n :: Text), "type" Aeson..= ("file" :: Text)] | n <- names]
                desk = LaptopEntry "desk" 8080 (Just True)
                d = ".proj.lab.example.org"
            assertEqual "" [("a-desk" <> d, Names.SignedIn), ("b-desk-public" <> d, Names.Public)] (publishedNames open desk (said ["a-desk" <> d, "b-desk-public" <> d, "a-laptop" <> d, "desk.example.net", "\ESC[2J-desk" <> d, "hello" <> d]))
            assertEqual "" [] (publishedNames open desk "<html>")
        , testProperty "a name goes to the laptop it says and to no other, and without the sign-in only when it says public" $
            forAll (elements ["a", "demo", "a-laptop", "x-desk", "x-laptop-public", "public", "a-b-c"]) $ \name ->
                forAll (elements ["laptop", "desk"]) $ \l -> forAll (elements [Names.SignedIn, Names.Public]) $ \access ->
                    let h = Names.hostName "proj.lab.example.org" l access name
                        found = [f | Just g <- [(edgeConfigOf open).edge_gate], f <- g.gate_families, f.family_suffix `Text.isSuffixOf` h]
                        address = if l == "laptop" then "10.99.0.2" else "10.99.0.3"
                     in counterexample (Text.unpack h) $
                            [(f.family_upstream.upstream_host, f.family_open) | f <- found]
                                === [(address, access == Names.Public) | access == Names.SignedIn || l == "desk"]
        , testCase "a network another interface has" $ do
            let out = "1: lo    inet 127.0.0.1/8 scope host lo\n2: eth0    inet 192.0.2.10/24 brd 192.0.2.255 scope global eth0\n5: podman0    inet 10.88.0.1/16 scope global podman0\n6: wg-sites    inet 10.99.0.1/24 scope global wg-sites\n"
            assertEqual "podman's" ["podman0 has 10.88.0.1/16"] (overlapping "wg-sites" "10.88.0.0/24" out)
            assertEqual "its own is not another's" [] (overlapping "wg-sites" "10.99.0.0/24" out)
            assertEqual "" ["wg-sites has 10.99.0.1/24"] (overlapping "wg1" "10.0.0.0/9" (Text.replace "10.88" "172.16" out))
        , testProperty "two networks overlap when one holds the other's address, either way round" $
            forAll ((,,,) <$> octet <*> octet <*> choose (8, 24) <*> choose (8, 24)) $ \(a, b, m, n) ->
                let net x l = "10." <> tshow x <> ".0.0/" <> tshow (l :: Int)
                    sees x l y k = not (null (overlapping "wg" (net x l) ("2: eth0    inet " <> net y k <> " scope global eth0")))
                 in counterexample (show (net a m, net b n)) (sees a m b n === sees b n a m .&&. (if a == b then sees a m b n === True else property True))
        , testCase "the front: loopback, the host's network, the app's address, its own copies of the secrets" $ do
            let p = Project "private" (BehindSignIn signIn)
                front = frontOf full p signIn
                rendered = Quadlet.renderContainer (Sso.frontContainer front)
            mapM_
                (\t -> assertBool (Text.unpack t) (t `Text.isInfixOf` rendered))
                ["Network=host", "--http-address=127.0.0.1:9011", "--upstream=http://10.99.0.2:8080/", "--github-user=alice", "--redirect-url=https://private.proj.lab.example.org/oauth2/callback", "--session-cookie-minimal=true"]
            assertBool "the original is not bound" (not ("/etc/example" `Text.isInfixOf` rendered))
            assertEqual "" ("127.0.0.1", 9011) (last [(h, n) | r <- (edgeConfigOf full).edge_routes, let Upstream h n = r.route_upstream])
            assertBool "" ("podman-quadlet" `elem` shorthands (Only "private" full))
        , testCase "an empty allow-list is nobody, for both providers" $
            mapM_
                (\provider -> let f = signIn{signin_provider = provider, signin_allow = []} in assertEqual "" Sso.AllowNobody (Sso.ssoAllow (frontOf full (Project "private" (BehindSignIn f)) f)))
                ["github", "google"]
        , testCase "a sign-in without the new fields reads and renders as before" $ do
            let old = "{\"provider\":\"github\",\"image\":\"i\",\"client_id\":\"Iv1.0\",\"client_secret_file\":\"/s\",\"allow\":[\"alice\"],\"loopback_port\":9011,\"host\":\"10.99.0.2\",\"port\":8080}"
            f <- either assertFailure pure (Aeson.eitherDecode old)
            assertEqual "" signIn{signin_image = "i", signin_client_secret_file = "/s"} f
            let args = Sso.frontArgs (frontOf full (Project "private" (BehindSignIn f)) f)
            assertBool (show args) ("--skip-provider-button=true" `elem` args)
            assertBool (show args) (not (any (\a -> any (`Text.isPrefixOf` a) ["--banner", "--pass-", "--standard-logging"]) args))
        , testCase "addresses in a file: the front stands on its own copy, and no text has them or a digest" $ withSystemTempDirectory "sites" $ \tmp -> do
            let f = googleSignIn{signin_allow_file = Just (tmp </> "allow")}
                p = Project "private" (BehindSignIn f)
                s = full{sites_projects = [p], sites_state_dir = tmp </> "state"}
                private = "carol@example.org\n" :: Text
                ns = nodes (Only "private" s)
                copy = mkRef "file-contents" (signInAllowList s p)
                texts = Text.unlines (concat [n.shorthand : n.extension.help : n.extension.notes | n <- Map.elems ns] <> [Quadlet.renderContainer (Sso.frontContainer (frontOf s p f)), tshow s])
            TextIO.writeFile (tmp </> "allow") private
            assertEqual "" (Sso.AllowEmailsFile (signInAllowList s p)) (Sso.ssoAllow (frontOf s p f))
            assertBool "no copy" (Map.member copy ns)
            mapM_ (\t -> assertBool (Text.unpack t) (not (t `Text.isInfixOf` texts))) ["carol", FS.hashBytes (Text.encodeUtf8 private), "content-hash: " <> FS.hashBytes (Text.encodeUtf8 (Text.strip private))]
            -- a bad line is refused without being repeated
            TextIO.writeFile (tmp </> "allow") "carol at example.org\n"
            refused <- maybe (assertFailure "no copy") (\n -> try n.extension.up) (Map.lookup copy ns) :: IO (Either SomeException ())
            either (\e -> assertBool (show e) ("line 1" `isInfixOf` show e && not ("carol" `isInfixOf` show e))) (const (assertFailure "a line that is not an address is taken")) refused
        , testCase "a front with private accounts: nginx logs its name without the query, and no other name" $ do
            let names f = (edgeConfigOf full{sites_projects = [Project "private" (BehindSignIn f), Project "hello" (InContainer hello)]}).edge_private_names
            assertEqual "" ["private.proj.lab.example.org"] (names googleSignIn)
            assertEqual "" [] (names signIn)
        , testProperty "an address file: exactly its addresses, one per line; none is an empty list" $
            forAll (listOf (elements ["alice@example.org", "Bob@example.net", "c+d@example.org"])) $ \given ->
                forAll (listOf (elements ["", "  ", "# a comment"])) $ \noise ->
                    forAll (elements ["\n", "\r\n"]) $ \eol ->
                        addressList (Text.encodeUtf8 (Text.concat [l <> eol | l <- noise <> map (" " <>) given <> noise])) === Right (Text.encodeUtf8 (Text.unlines given))
        , testProperty "an address file never lets a domain, a wildcard or two on a line through" $
            forAll (elements ["*", "@example.org", "*@", "example.org", "a@b,c@d", "a@b c@d", "\"a@b\"", "a@b@c"]) $ \bad ->
                isLeft (addressList (Text.encodeUtf8 ("alice@example.org\n" <> bad <> "\n")))
        , testProperty "a secret loses its last line breaks and nothing else; one that is empty or has two lines is refused" $
            forAll (listOf (elements "ab =\t")) $ \body ->
                forAll (elements ["", "\n", "\r\n", "\n\n"]) $ \end ->
                    let got = usableSecret (C8.pack (body <> end))
                     in (if null body then isLeft got === True else got === Right (C8.pack body))
                            .&&. isLeft (usableSecret (C8.pack ("a\n" <> body <> "b" <> end))) === True
        , testCase "one site taken away leaves the binary the others run" $ do
            let kept = [n.shorthand | n <- Map.elems (nodes (Only "www.ks.lab.example.org" spec{sites_kitchen_sink_bin = Just "/srv/kitchen-sink"})), "kept by run down: shared" `elem` n.extension.notes]
            assertEqual "" ["directory", "file-copy"] (sort kept)
        , testCase "run down keeps every key and certificate" $ withSystemTempDirectory "sites" $ \tmp -> do
            let here = spec{sites_state_dir = tmp </> "state"}
                files =
                    [certificatePath here, tmp </> "state/projects/letsencrypt-staging/key/wildcard.key", tmp </> "state/projects/letsencrypt-staging/account/account.jwk", siteStateDir here site </> "account.jwk"]
                stateDirs = [n | n <- Map.elems (nodes (Apply here)), n.shorthand `elem` ["directory", "retained-directory"], any ((tmp </> "state") `isInfixOf`) (map Text.unpack [n.extension.help])]
            mapM_ (\f -> createDirectoryIfMissing True (dirOf f) >> TextIO.writeFile f "x") files
            assertEqual "state, key, csr, account, certificate, site" 6 (length stateDirs)
            mapM_ (\n -> n.extension.up) stateDirs
            mode <- (`mod` 0o1000) . fileMode <$> getFileStatus (tmp </> "state")
            assertEqual "root's alone" 0o700 mode
            mapM_ (\n -> n.extension.down) stateDirs
            mapM_ (\f -> assertBool f =<< doesFileExist f) files
        , testCase "agents: a name behind the shared sign-in, over a socket" $ do
            let added = either (error . show) id (agentsAddition open plan)
                s = withAddition open added
                table = NginxEdge.renderRouteTable (edgeConfigOf s)
                block = Text.unlines (takeWhile (/= "}") (dropWhile (not . ("server_name agents.proj" `Text.isInfixOf`)) (Text.lines table)))
            assertEqual "" (Addition [Project "agents" (AtSocket "/run/agents-exe-front.sock")] ["agents"]) added
            assertEqual "" [] (problems s)
            assertEqual "" [] (NginxEdge.validate (edgeConfigOf s))
            assertEqual "the declaration's own list stays" (Just ["hello", "agents"]) (sites_experiments s >>= experiments_projects)
            mapM_ (\t -> assertBool (Text.unpack (t <> "\n" <> table)) (t `Text.isInfixOf` block)) ["proxy_pass http://unix:/run/agents-exe-front.sock;", "proxy_buffering off;", "auth_request ", "client_max_body_size 64m;"]
            assertEqual "nothing for the others" (1 + Text.count "proxy_buffering off" (NginxEdge.renderRouteTable (edgeConfigOf open))) (Text.count "proxy_buffering off" table)
            assertEqual "nothing without it" 0 (Text.count "agents" (NginxEdge.renderRouteTable (edgeConfigOf open)))
        , testCase "agents: refused where they would be open to everybody" $ do
            let refused s p = assertBool (show p) (either (not . null) (const False) (agentsAddition s p))
                at u = plan{plan_agents = agents{AgentsExe.agents_url = u}}
            refused full plan
            refused spec plan
            refused open (at "https://agents.example.net")
            refused open (at "https://a.agents.proj.lab.example.org")
            refused open (at "https://hello.proj.lab.example.org")
            refused open (at "https://signin.proj.lab.example.org")
        , testCase "agents: what is added stays when the declaration is applied by itself" $ withSystemTempDirectory "sites" $ \tmp -> do
            let file = tmp </> "sites.json"
                Right added = agentsAddition open plan
            LC8.writeFile file (Aeson.encode open)
            assertEqual "none yet" open =<< readDeclaration file
            createDirectoryIfMissing True (additionsDir file)
            LC8.writeFile (additionsDir file </> "agents-exe.json") (Aeson.encode added)
            TextIO.writeFile (additionsDir file </> "agents-exe.json.new") "half a fi"
            assertEqual "" (withAddition open added) =<< readDeclaration file
        , testCase "agents: directives come back, and a key's file is all that is said of a key" $ do
            let there = Remote.destination ("op", "server") (Bootstrap.ThisPlatformOnly (Self.SelfPath "/opt/salmon-sites"))
                ds = [AgentsHere plan, AgentsAt there plan]
            mapM_ (\d -> assertEqual "" (Just d) (Aeson.decode (Aeson.encode d))) ds
            assertBool "" ("agents-only-there" `elem` shorthands (AgentsHere plan))
            let google who = plan{plan_agents = agents{AgentsExe.agents_keys = [AgentsExe.Key "main" (AgentsExe.FromGoogle (AgentsExe.GoogleSecret "made-up-project" "llm-main" "latest" Nothing who))]}}
                reader = Just "serviceAccount:agents@made-up-project.iam.gserviceaccount.com"
                grants = length . filter (== "gcp-iam-binding") . shorthands
            assertEqual "who may read a key of Google's is said by the machine that declares, when asked to" [1, 0, 0] (map grants [AgentsAt there (google reader), AgentsAt there (google Nothing), AgentsHere (google reader)])
            assertEqual "nothing is sent of an invalid one" ["agents-refused"] (shorthands (AgentsAt there plan{plan_agents = agents{AgentsExe.agents_agents = []}}))
        ]
  where
    behind f = spec{sites_projects = [Project "private" (BehindSignIn f), Project "hello" (InContainer hello)]}
    octet = choose (0, 255 :: Int)
    tshow :: (Show a) => a -> Text
    tshow = Text.pack . show
    dirOf = reverse . drop 1 . dropWhile (/= '/') . reverse

    replaceFirst :: String -> String -> String -> String
    replaceFirst a b s@(c : cs)
        | take (length a) s == a = b <> drop (length a) s
        | otherwise = c : replaceFirst a b cs
    replaceFirst _ _ [] = []

nodes = Dag.dagNodes . folded

folded :: Directive -> Dag.Dag Extension
folded = Dag.foldDag Dag.sameRepresentative . runIdentity . expand . sitesOp silent

-- | Every node this one waits for, transitively.
reachable :: Dag.Dag Extension -> Ref -> Set.Set Ref
reachable dag = go Set.empty . pure
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise = go (Set.insert r seen) (toList (Map.findWithDefault mempty r (Dag.dagDependencies dag)) <> rest)

shorthands :: Directive -> [Text]
shorthands = fmap (.shorthand) . Map.elems . nodes
