# Setting up a disposable GCP project for salmon's real-GCP tests

salmon's GCP builtins are tested at Layer 0 only: the rendered `gcloud`
command lines and the code that reads gcloud's output. Nothing in the
default `cabal test` calls Google. The **real-GCP tier** ("Layer 4") is a
test group in `salmon-apps-test` that runs two binaries against a real
project. It runs only when you set two environment variables, and is
skipped with a printed message otherwise:

- `salmon-gcp-toy` at tier 0: a bucket, a service account, an Artifact
  Registry repository and an IAM binding on each;
- `salmon-cloudrun`: one Cloud Run service from Google's public `hello`
  image, the service account it runs as, and a Secret Manager secret
  bound to it as an environment variable.

Each is taken through `run up`, a second `run up` that should change
nothing, and `run down`. Then the harness lists what is left in the
project. It also checks the Cloud Run ownership guard: a service with the
turnup's name but without salmon's label must be neither deleted nor
deployed over.

This guide is for the person who provides the project. Every step uses
placeholders: `PROJECT_ID`, `BILLING_ACCOUNT_ID`, `ORG_ID`, `REGION`, and a
key path you choose. None of them goes in the repository.

**Status: run twice against a real project, on 2026-12-22, and passed**
(the record is in `resources/gcp-toy-validation.md`). The harness's Layer 0 tests (in `salmon-apps/test/Test/GcpLiveSpec.hs`)
check the skip, the environment and command lines it builds, how it reads
results, and what it is allowed to delete. The roles below come from
reading what the two binaries call; they were enough for those runs. Whether
each one is strictly needed was not tested.

## The short way: one command

`salmon-gcp-test-env` does sections 1 to 5 from an account, a billing account
and a project name; the script then runs the tests of section 6:

```sh
gcloud auth login
salmon-apps/scripts/gcp-test-env.sh \
  --account YOU@EXAMPLE.ORG --billing-account BILLING_ACCOUNT_ID --project PROJECT_ID
```

- `SETUP_ONLY=1` stops before the tests. The setup can be run again: what is
  in place is skipped.
- The project is created in the account's only organization; pass
  `--organization` or `--folder` if there are several. The budget is 5 units
  of the billing account's currency (`--budget`).
- A project that exists and that the binary did not create is refused.
  `--adopt` uses it as it is; it is then never deleted. An adopted project's
  budget is found by name: pass `--budget-name` if it already has one.
- If the organization blocks service-account keys (section 5),
  `--lift-key-policy` lifts that on this project while the key is created,
  then puts it back. If the process is killed in between, remove the exception
  as section 5 shows.
- It also enables `compute.googleapis.com` and grants
  `roles/compute.instanceAdmin.v1` and `roles/compute.securityAdmin`, for tests
  that make VMs. `--no-vms` leaves the three out; today's tests do not need
  them.
- `run down` keeps everything. With `--delete-on-down` in the declaration it
  deletes the budget, the local key and the project, and only a project the
  binary created.

The sections below are the same setup by hand, and say why each piece is
needed.

## 1. Create a project used only for these tests

Use a project that holds nothing else. Clean-up is scoped by name, but a
project with nothing else in it is what keeps a wrong guess cheap.

```sh
gcloud projects create PROJECT_ID              # add --organization=ORG_ID or --folder=FOLDER_ID if you use one
gcloud billing projects link PROJECT_ID --billing-account=BILLING_ACCOUNT_ID
```

Run these as yourself, with your own gcloud login. The tests never
create, link or delete the project. The toy runs with `--existing-project`.

## 2. Set a budget with alerts

```sh
gcloud services enable billingbudgets.googleapis.com --project=PROJECT_ID
gcloud billing budgets create \
  --billing-project=PROJECT_ID \
  --billing-account=BILLING_ACCOUNT_ID \
  --display-name="salmon real-GCP tests" \
  --budget-amount=5EUR \
  --filter-projects=projects/PROJECT_ID \
  --threshold-rule=percent=0.5 \
  --threshold-rule=percent=0.9 \
  --threshold-rule=percent=1.0
gcloud services disable billingbudgets.googleapis.com --project=PROJECT_ID
```

The amount must be in the billing account's own currency
(`gcloud billing accounts describe BILLING_ACCOUNT_ID
--format='value(currencyCode)'`): write `5USD` for an account billed in
dollars. The Budgets API is only needed to create the budget, through a
project that has it enabled (`--billing-project`); the tests do not use it.
In a project a few minutes old the command can fail with
`USER_PROJECT_DENIED` or `SERVICE_DISABLED`: wait a little and retry.

(The console equivalent: Billing → Budgets & alerts → Create budget, scoped
to this project.) **A budget only alerts; it does not stop spending.** The
simple way to cap spending is to unlink billing between runs and relink it
before the next one:

```sh
gcloud billing projects unlink PROJECT_ID      # stops billable services in the project
gcloud billing projects link PROJECT_ID --billing-account=BILLING_ACCOUNT_ID
```

What a run should cost, from list prices and not measured: no request
ever reaches the Cloud Run service, so with no minimum instances it costs
nothing at rest. The bucket and the repository stay empty. The secret has
one version for a few minutes. Expect a few cents at most per run. A
€5 budget with alerts at 50/90/100% is plenty.

## 3. Enable exactly these APIs

```sh
gcloud services enable --project=PROJECT_ID \
  artifactregistry.googleapis.com \
  iam.googleapis.com \
  run.googleapis.com \
  secretmanager.googleapis.com \
  serviceusage.googleapis.com \
  storage.googleapis.com
```

| API | Why |
|---|---|
| `artifactregistry.googleapis.com` | the toy's repository |
| `iam.googleapis.com` | the two service accounts the tests create |
| `run.googleapis.com` | the Cloud Run service, and the decoy |
| `secretmanager.googleapis.com` | the turnup's secret |
| `serviceusage.googleapis.com` | listing enabled APIs (the pre-flight, and every `gcp-service-enable` node's check) |
| `storage.googleapis.com` | the toy's bucket |

The list is not hand-copied. A Layer 0 test (`apisMatch`) checks that it
is exactly the set of APIs the two graphs enable, plus Service Usage. The
harness starts with a pre-flight (`gcloud services list --enabled`) that
refuses to run, naming the missing APIs, before anything is created.

Enable them yourself instead of letting the tests do it. Both binaries
declare a `gcp-service-enable` node for each API, and its check
(`services list`) finds the API already enabled, so its `up` never runs. The
service account therefore needs no right to enable APIs (see the first role
below). To exercise the enable step itself, grant
`roles/serviceusage.serviceUsageAdmin` instead and skip this step.

## 4. Create the service account the tests act as, with these roles only

```sh
gcloud iam service-accounts create salmon-tests \
  --project=PROJECT_ID --display-name="salmon real-GCP tests"

SA=salmon-tests@PROJECT_ID.iam.gserviceaccount.com
for role in \
  roles/serviceusage.serviceUsageConsumer \
  roles/storage.admin \
  roles/artifactregistry.admin \
  roles/iam.serviceAccountAdmin \
  roles/iam.serviceAccountUser \
  roles/run.developer \
  roles/secretmanager.admin
do
  gcloud projects add-iam-policy-binding PROJECT_ID \
    --member="serviceAccount:$SA" --role="$role" --condition=None
done
```

Do not give it a name starting with `slt-` or `slc-`. Those prefixes mark
what the tests create (see section 7).

| Role | What needs it |
|---|---|
| `roles/serviceusage.serviceUsageConsumer` | `gcloud services list --enabled`: the pre-flight and the API nodes' checks. It cannot enable an API (step 3 does that). |
| `roles/storage.admin` | the toy's bucket: create, describe, delete; the IAM binding on it (`storage.objectViewer` for the toy's account), which needs `setIamPolicy`; listing buckets for the sweep |
| `roles/artifactregistry.admin` | the toy's repository: create, describe, delete; the IAM binding on it (`artifactregistry.reader`); listing |
| `roles/iam.serviceAccountAdmin` | create, describe, delete and list the toy's account (`<prefix>-sa`) and the account the Cloud Run service runs as (`<name>-run`) |
| `roles/iam.serviceAccountUser` | deploying the service (and the decoy) *as* the `<name>-run` account (`iam.serviceAccounts.actAs`). It is granted on the project because that account only exists during the run. In a project used only for tests, that is acceptable; elsewhere it is not, since it lets the key act as every account in the project. |
| `roles/run.developer` | deploy, describe, list and delete Cloud Run services. Not `run.admin`: the test service is callable only with IAM, and nothing sets an IAM policy on a service. |
| `roles/secretmanager.admin` | create the secret, add its version, read the latest version (the version node's check compares the bytes), grant `secretmanager.secretAccessor` on it to `<name>-run` (`setIamPolicy`), list secrets, and delete the secret at clean-up |

Nothing here grants project-level IAM administration, billing, or project
creation or deletion. If the first run fails on a missing permission,
gcloud's error names it, and the failing step's log (section 6) has the
whole message. Add the role that carries it, and say so in the module
notes so this table can be corrected.

## 5. Create a key and keep it outside every repository

```sh
mkdir -p ~/.config/salmon-test-keys && chmod 700 ~/.config/salmon-test-keys
gcloud iam service-accounts keys create ~/.config/salmon-test-keys/PROJECT_ID.json \
  --iam-account="$SA" --project=PROJECT_ID
chmod 600 ~/.config/salmon-test-keys/PROJECT_ID.json
```

Any absolute path will do. Before it starts, the harness refuses a key file
that:

- is not a regular file;
- group or others may read or write (anything other than `600`/`400`);
- lies inside the checkout it runs from (any directory with a
  `cabal.project` above the test's working directory).

An organization policy may refuse to create the key: new organizations
enforce `iam.managed.disableServiceAccountKeyCreation` by default (older
ones may have `iam.disableServiceAccountKeyCreation`). In that case either
make an exception for this project only, or tell the maintainers so they can
add another way to authenticate. No other way exists yet.

The exception, for someone allowed to administer organization policies.
Lift it, create the key, then remove the exception. The key keeps working,
since the policy only blocks creating new ones:

```sh
gcloud services enable orgpolicy.googleapis.com --project=PROJECT_ID
cat > key-exception.yaml <<'YAML'
name: projects/PROJECT_ID/policies/iam.managed.disableServiceAccountKeyCreation
spec:
  rules:
  - enforce: false
YAML
gcloud org-policies set-policy key-exception.yaml
# create the key as above; the change can take a minute or two to apply, so retry
gcloud org-policies delete iam.managed.disableServiceAccountKeyCreation --project=PROJECT_ID
gcloud org-policies describe iam.managed.disableServiceAccountKeyCreation \
  --project=PROJECT_ID --effective             # must say enforce: true again
gcloud services disable orgpolicy.googleapis.com --project=PROJECT_ID
```

Under such a policy, every new key needs the exception again (section 8).

How the key is used:

- The harness never opens it. It checks the file's type and mode, then
  passes the path to the child processes through two environment
  variables only:
  - `CLOUDSDK_AUTH_CREDENTIAL_FILE_OVERRIDE` for every `gcloud` call. This
    is gcloud's hidden `auth/credential_file_override` property, read from
    `googlecloudsdk/core/credentials/store.py` in SDK 596.
  - `GOOGLE_APPLICATION_CREDENTIALS` for the `gcp-adc` node.
- The path is never part of any command line.
- gcloud gets a configuration directory of its own for the run
  (`CLOUDSDK_CONFIG` in a temporary directory, deleted afterwards). Your own
  gcloud login, account and default project are therefore never read or
  changed, and every inherited `CLOUDSDK_*` and `GOOGLE_*` variable is
  dropped.
- gcloud does name the file in some output. With the override set, it
  appends "authenticated as … using the credentials in PATH" to API error
  messages (`api_lib/util/exceptions.py`), and it writes "Using alternate
  credentials from file" to its own log. Its log is in the deleted
  directory. Everything the harness writes (step logs, the summary, a test
  failure) goes through a redaction that replaces the path with
  `<SALMON_TEST_GCP_KEY_FILE>`.

## 6. Run the tests

The environment variables the tier reads:

| Variable | |
|---|---|
| `SALMON_TEST_GCP_PROJECT` | **required**: `PROJECT_ID` |
| `SALMON_TEST_GCP_KEY_FILE` | **required**: the key's absolute path |
| `SALMON_TEST_GCP_REGION` | optional, default `europe-west1` |
| `SALMON_TEST_GCP_LOG_DIR` | optional: where the step logs and `summary.txt` go (default: a new temporary directory, printed at the start) |
| `SALMON_TEST_GCP_TOY_BIN`, `SALMON_TEST_GCP_CLOUDRUN_BIN` | optional: the two binaries, when they are not on `PATH` (`cabal test` puts them there through `build-tool-depends`) |

If neither required variable is set, the group prints `SKIPPED (Layer 4,
real GCP): ...` and passes. That is the default for everybody else. If
only one is set, or a value is unusable (not a project id, a relative key
path), it prints a `SKIPPED` line saying which and runs nothing. Once both
are set, a missing `gcloud`, a missing binary or a refused key file makes
the test **fail**, because you asked for the run.

```sh
export SALMON_TEST_GCP_PROJECT=PROJECT_ID
export SALMON_TEST_GCP_KEY_FILE=$HOME/.config/salmon-test-keys/PROJECT_ID.json
export SALMON_TEST_GCP_LOG_DIR=$HOME/salmon-gcp-runs/$(date +%Y%m%dT%H%M%S)

cabal test salmon-apps --test-show-details=direct \
  --test-option=-p --test-option='/Layer 4/'
```

What happens, in order:

1. **Pre-flight**: `gcloud services list --enabled`, which checks the key,
   the project and the APIs in one call. On failure nothing is created.
2. **The toy** (`salmon-gcp-toy config --existing-project --tier 0 --prefix
   slt-XXXXXX`): `run up`, a listing that must show the bucket
   `PROJECT_ID-slt-XXXXXX`, the account `slt-XXXXXX-sa@…` and the repository
   `slt-XXXXXX-repo`, a second `run up` in which every node with a check
   must be skipped, `run down`, and a listing in which none of them may
   remain.
3. **The Cloud Run turnup** (a generated `turnup.json`, name `slc-XXXXXX`):
   `run up`, a listing that must show the service `slc-XXXXXX-hello`
   labelled `salmon-turnup=slc-XXXXXX`, the account `slc-XXXXXX-run@…` and
   the secret `slc-XXXXXX-greeting`, the idle second `run up`, then
   `run down`. Afterwards the service must be gone, and the account and
   the secret must still be there: `salmon-cloudrun` keeps both on purpose,
   because nothing marks them as its own.
4. **The ownership guard**: the harness deploys `slc-XXXXXX-hello` itself,
   without the label. A `run down` must leave it in place, and a `run up`
   must fail on it without deploying over it.
5. **Clean-up and sweep**: the harness lists everything and deletes what
   carries this run's names: the kept account and secret, and the decoy.
   Anything else of this run that is still there means a `down` left it.
   It is reported as a problem even though it is deleted now. A final
   listing must find nothing of this run. Leftovers of *earlier* runs
   (other `slt-`/`slc-` names) are printed as warnings and left alone.

`XXXXXX` is a base-36 stamp of the start time, so two runs never share a
name. The steps run in that order and nothing runs in parallel. A failure
does not stop the later steps: `down`, clean-up and the sweep always run,
and the test fails at the end listing every problem.

Duration: 298 and 195 seconds for the two recorded runs, in `europe-west1`.

Each child process gets an empty pipe on standard input, never the
terminal's. The salmon binaries read their directive from that pipe.
Every `gcloud` call the harness makes carries `--quiet`, and so does every
call the builtins make (`Gcp.Core.quietly`).

## 7. After a run: check that nothing is left billing

Run these with your own account. The `slt-`/`slc-` names are the tests':

```sh
gcloud storage buckets list         --project=PROJECT_ID --format='value(name)'
gcloud iam service-accounts list    --project=PROJECT_ID --format='value(email)'
gcloud artifacts repositories list  --project=PROJECT_ID --location=REGION --format='value(name)'
gcloud run services list            --project=PROJECT_ID --region=REGION --format='value(metadata.name)'
gcloud secrets list                 --project=PROJECT_ID --format='value(name)'
```

Only `salmon-tests@…` (and the project's default accounts, if any) should
be listed. If a `slt-`/`slc-` resource remains, the run's `summary.txt`
says which step left it. Delete it by hand:

```sh
gcloud storage buckets delete gs://PROJECT_ID-slt-XXXXXX --project=PROJECT_ID
gcloud iam service-accounts delete slt-XXXXXX-sa@PROJECT_ID.iam.gserviceaccount.com --project=PROJECT_ID
gcloud artifacts repositories delete slt-XXXXXX-repo --location=REGION --project=PROJECT_ID
gcloud run services delete slc-XXXXXX-hello --region=REGION --project=PROJECT_ID
gcloud secrets delete slc-XXXXXX-greeting --project=PROJECT_ID
```

Billing shows up with a delay of hours, so check the billing report for
the project the next day.

## 8. Revoke the key, or delete the project

Between campaigns, delete the key. The account and its roles can stay:

```sh
gcloud iam service-accounts keys list --iam-account="$SA" --project=PROJECT_ID
gcloud iam service-accounts keys delete KEY_ID --iam-account="$SA" --project=PROJECT_ID
rm ~/.config/salmon-test-keys/PROJECT_ID.json
```

When you are done for good:

```sh
gcloud projects delete PROJECT_ID
```

A deleted project is `DELETE_REQUESTED` for about 30 days. During that time
it can be restored, and its id cannot be reused. Deleting it also deletes
the service account and every key it had.

## What gets recorded

After a real run, record what ran (resources, region, duration, which
steps passed) and what did not in `resources/gcp-toy-validation.md` and in
the module notes' `salmon-cloudrun` and `Test.GcpLive` entries. The
website's GCP article is written from those records.
