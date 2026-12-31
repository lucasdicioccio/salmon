#!/usr/bin/env bash
# Drives `salmon-gcp-toy` through up -> up -> down against a sandbox GCP
# project and reports what each pass did. Everything after the options is
# passed verbatim to `salmon-gcp-toy config`.
#
#   salmon-apps/scripts/gcp-toy-validate.sh [-y] [--keep] -- \
#       --project salmon-toy-$(date +%s) --organization ORG_ID \
#       --billing-account XXXXXX-XXXXXX-XXXXXX [--tier 1]
#
# Tier 1 deploys `FROM --base-image` (Google's hello sample by default) or,
# with `--containerfile PATH`, your own app built from PATH's directory; it
# must serve HTTP on $PORT. The two flags are mutually exclusive.
#
# Tier 2 boots a VM and provisions it over an SSH CA with this same binary. It
# takes two passes and this script drives both: the first reserves the address
# (GCP picks the IP, so nothing can name the machine before it exists), then
# the IP is read back and fed to `config --vm-ip` for the pass that provisions.
#
# With `--vm-internal-ip A --peer-internal-ip B` (two free addresses in the
# region's `default` subnet), tier 2 also boots a peer with no external
# address, pins both instances to those addresses, and has the VM fetch a page
# from the peer on B; the script reads back what the VM got.
#
# Tier 3 puts a regional external load balancer in front of that VM and checks
# it by fetching a page the VM only serves because the tier-2 hand-off
# declared a container there: a quadlet running an image this machine built
# and pushed to the toy's own repository (so tier 3 needs podman here, as tier
# 1 does), pulled on the VM as the instance's service account. A balancer that
# exists proves nothing (one in front of no server answers 502 just as well),
# so the verdict is a 200 carrying the project id and the image's name --
# allow a few minutes for the backend to pass its first health checks.
#
# What it checks, pass by pass:
#   up #1   everything comes up. If it fails, one retry is attempted and the
#           run is flagged: converging only on a retry usually means eventual
#           consistency (IAM propagation, a just-enabled API) that a node
#           does not wait out yet.
#   up #2   idempotency: every node with a real `check` must be skipped.
#           Nodes known to have no check are listed separately; anything
#           else re-applied is reported as unexpected.
#   down    teardown succeeds, then the resources are confirmed gone (a
#           created project must be DELETE_REQUESTED; resources in an
#           --existing-project must no longer describe).
#
# Logs and the directive land in $OUT (default gcp-toy-runs/<timestamp>).
# Environment: SALMON_GCP_TOY overrides the binary (default: cabal list-bin).
set -euo pipefail

YES=0
KEEP=0
while [[ $# -gt 0 ]]; do
    case "$1" in
        -y|--yes) YES=1; shift ;;
        --keep) KEEP=1; shift ;;
        --) shift; break ;;
        -h|--help) sed -n '2,40p' "$0"; exit 0 ;;
        *) break ;;
    esac
done

# A refusal must not read like a quiet, successful finish: every early exit
# goes through this, on stdout (where the rest of the run's output goes) with
# a banner in the same == style as a pass.
abort() {
    local headline=$1
    shift
    echo
    echo "=============================================================================="
    echo "== ABORTED: $headline"
    for line in "$@"; do
        echo "$line" | tr '|' '\n' | sed 's/^/==   /'
    done
    echo "=============================================================================="
    exit 1
}

CONFIG_ARGS=("$@")
BIN=${SALMON_GCP_TOY:-$(cabal list-bin salmon-gcp-toy)}
OUT=${OUT:-gcp-toy-runs/$(date +%Y%m%dT%H%M%S)}
mkdir -p "$OUT"
DIRECTIVE="$OUT/directive.json"

# a prompt from gcloud would hang a non-interactive `up` forever
export CLOUDSDK_CORE_DISABLE_PROMPTS=1

"$BIN" config "$@" > "$DIRECTIVE" || abort "salmon-gcp-toy config rejected these flags" "nothing was created; see the error above"
"$BIN" run tree < "$DIRECTIVE" > "$OUT/tree.txt"

field() { sed -E "s/.*\"$1\":(\"([^\"]*)\"|([^,}]*)).*/\2\3/" "$DIRECTIVE"; }
PROJECT=$(field project)
PREFIX=$(field prefix)
REGION=$(field region)
TIER=$(field tier)
WORKDIR=$(field workDir)
CREATES_PROJECT=1
grep -q '"createProjectUnder":null' "$DIRECTIVE" && CREATES_PROJECT=0

echo "== salmon-gcp-toy validation"
echo "   project:         $PROJECT (created by this run: $([[ $CREATES_PROJECT == 1 ]] && echo yes || echo no))"
echo "   tier:            $TIER, region $REGION, prefix $PREFIX"
echo "   gcloud account:  $(gcloud config get-value account 2>/dev/null)"
echo "   ambient project: $(gcloud config get-value project 2>/dev/null) (must not matter)"
echo "   logs:            $OUT"
echo "   graph:           $(grep -c '^[a-z]' "$OUT/tree.txt") nodes, see $OUT/tree.txt"
# Pre-flight the billing account: linking is the first thing that touches
# something the caller may not own, and a run that gets that far has already
# created a project. Cheaper to refuse here.
BILLING=$(field billingAccount)
if [[ -n $BILLING && $BILLING != null ]]; then
    billing_open=$(gcloud billing accounts describe "$BILLING" --format='value(open)' 2>/dev/null || true)
    case "$billing_open" in
        True|true) echo "   billing account:  $BILLING (open)" ;;
        False|false)
            abort "billing account $BILLING is CLOSED" \
                "a closed account cannot be linked; reopen it or pick another" \
                "nothing was created" ;;
        *)
            abort "billing account $BILLING is not visible to $(gcloud config get-value account 2>/dev/null)" \
                "open accounts this identity can see:" \
                "$(gcloud billing accounts list --filter=open=true --format='value(name,displayName)' 2>/dev/null | sed 's/^/  /' | tr '\n' '|' | sed 's/|$//')" \
                "nothing was created" ;;
    esac
fi

if [[ $YES != 1 ]]; then
    read -r -p "This creates billable resources in $PROJECT. Continue? [y/N] " answer
    [[ $answer == y || $answer == Y ]] || abort "not confirmed" "nothing was created" 
fi

# `run up`/`run down` print one UpDown report per line: Skip/Eval/Done/Failed/Blocked (Act {shorthand = "...", ...
node_of() { sed -E 's/^[A-Za-z]+ \(Act \{shorthand = "([^"]*)", extension = \[ [^ ]* : (.*) \]\}\).*/\1: \2/'; }

summarize() {
    local log=$1
    printf '   skip=%s eval=%s done=%s failed=%s blocked=%s\n' \
        "$(grep -c '^Skip ' "$log" || true)" "$(grep -c '^Eval ' "$log" || true)" \
        "$(grep -c '^Done ' "$log" || true)" "$(grep -c '^Failed ' "$log" || true)" \
        "$(grep -c '^Blocked ' "$log" || true)"
    grep '^Failed ' "$log" | node_of | sed 's/^/   FAILED  /' || true
    grep '^Failed ' "$log" | sed -E 's/.*\]\}\) //' | sed 's/^/           /' | cut -c1-400 || true
    # gcloud inherits stderr, so its own diagnosis is in the log: without this
    # the summary says which command failed but never says why.
    if grep -q '^Failed ' "$log"; then
        grep -h '^ERROR:' "$log" | sort -u | head -5 | cut -c1-400 | sed 's/^/           /' || true
        grep -hE '^ +(permission|reason|constraint):' "$log" | sort -u | head -5 | sed 's/^ */           /' || true
    fi
    grep '^Blocked ' "$log" | node_of | sed 's/^/   blocked /' || true
}

run_pass() {
    local name=$1 verb=$2
    echo "== $name"
    local rc=0
    "$BIN" run "$verb" < "$DIRECTIVE" > "$OUT/$name.log" 2>&1 || rc=$?
    summarize "$OUT/$name.log"
    return $rc
}

VERDICT=()

# Tier 2, pass one: bring up the address (and the rest of the infrastructure),
# then read the IP GCP picked and re-issue the directive with it. Only then can
# a graph name the machine it is about to ssh into.
if [[ $TIER -ge 2 ]]; then
    VM_USER=$(field vmUser)
    if ! run_pass up-infra up; then
        abort "the tier-2 infrastructure pass failed (see $OUT/up-infra.log)" \
            "whatever came up is STILL UP; nothing was torn down" \
            "inspect, then: $BIN run down < $DIRECTIVE"
    fi
    VM_IP=$(gcloud compute addresses describe "$PREFIX-ip" --region "$REGION" --project "$PROJECT" --format='value(address)' 2>/dev/null || true)
    [[ -n $VM_IP ]] || abort "could not read the reserved address $PREFIX-ip" "the VM exists but nothing can name it; $BIN run down < $DIRECTIVE"
    echo "   reserved IP:     $VM_IP (re-issuing the directive with --vm-ip)"
    "$BIN" config "${CONFIG_ARGS[@]}" --vm-ip "$VM_IP" > "$DIRECTIVE" \
        || abort "salmon-gcp-toy config rejected --vm-ip $VM_IP" "the infrastructure is up: $BIN run down < $DIRECTIVE"
    # with --host-certificates, this script knows the VM as the recipe does
    HOST_CHECK=(-o StrictHostKeyChecking=accept-new)
    if grep -q '"vmHostCertificates":true' "$DIRECTIVE"; then
        VM_NAME="$PREFIX-vm.$(field vmZone).c.$PROJECT.internal"
        HOST_CHECK=(-o StrictHostKeyChecking=yes -o GlobalKnownHostsFile=/dev/null -o "HostKeyAlias=$VM_NAME"
            -o "UserKnownHostsFile=$WORKDIR/ssh/hosts/$VM_NAME.known_hosts")
        VERDICT+=("vm: known by its host certificate as $VM_NAME, or none of the lines below could be read")
    fi
fi

if run_pass up-1 up; then
    VERDICT+=("up: converged on the first pass")
elif run_pass up-retry up; then
    VERDICT+=("up: converged ONLY ON RETRY (see $OUT/up-1.log)")
else
    abort "up failed twice (see $OUT/up-retry.log)" \
        "whatever came up is STILL UP; nothing was torn down" \
        "inspect, then: $BIN run down < $DIRECTIVE" 
fi

# Nodes with no `check` today, so re-applying them is expected. The tier-2
# ones are the expensive half of this list: rsync:sendfile re-uploads the
# binary and ssh:call re-runs the remote directive on every pass. That is
# salmon's behaviour today, not a defect of the toy -- and the remote pass is
# itself idempotent, which is what the marker check below reads.
NO_CHECK='^(gcloud|gcp-toy|gcp-toy-vm-infra|gcp-toy-on-vm|gcp-toy-peer-reached|gcp-toy-secret-read|gcp-toy-dns-name-servers|gcp-cloudrun-deploy|gcp-vm-provision|gcp-metadata-ssh-ca|podman-build|podman-login|podman-push|directory|deb|pre-existing-file|remote|self-call|copy-oneself|ssh:call|rsync:sendfile): '
run_pass up-2 up || VERDICT+=("idempotency pass: FAILED")
UNEXPECTED=$(grep '^Eval ' "$OUT/up-2.log" | node_of | grep -Ev "$NO_CHECK" || true)
EXPECTED=$(grep '^Eval ' "$OUT/up-2.log" | node_of | grep -E "$NO_CHECK" | cut -d: -f1 | sort | uniq -c | tr '\n' ' ' || true)
echo "   re-applied (no check, expected): ${EXPECTED:-none}"
if [[ -n $UNEXPECTED ]]; then
    echo "$UNEXPECTED" | sed 's/^/   RE-APPLIED DESPITE A CHECK: /'
    VERDICT+=("idempotency: $(echo "$UNEXPECTED" | wc -l) node(s) with a check were re-applied")
else
    VERDICT+=("idempotency: every checked node was skipped")
fi

# With --dns-zone: the name servers Cloud DNS assigned, which is what goes to
# the registrar. The toy's own node printed them during the pass (read through
# CloudDns.readNameServers); this reads them independently and compares.
DNS_ZONE=$(field dnsZone)
if [[ -n $DNS_ZONE && $DNS_ZONE != null ]]; then
    echo "== verify the DNS zone's assigned name servers"
    printed=$(grep -h '^name servers for ' "$OUT/up-1.log" "$OUT/up-retry.log" 2>/dev/null | tail -1 || true)
    assigned=$(gcloud dns managed-zones describe "$PREFIX-zone" --project "$PROJECT" --format='value(nameServers)' 2>/dev/null | tr ';' ' ' || true)
    echo "   printed by the toy: ${printed:-nothing}"
    echo "   gcloud says:        ${assigned:-nothing}"
    if [[ -n $assigned && $printed == *"$assigned" ]]; then
        VERDICT+=("dns: zone $PREFIX-zone for $DNS_ZONE, delegate to: $assigned")
    else
        VERDICT+=("dns: NAME SERVERS NOT PRINTED, or not the ones gcloud reports")
    fi
fi

# The VM half is only really proven by what the uploaded binary left behind.
if [[ $TIER -ge 2 ]]; then
    echo "== verify the VM was provisioned by the uploaded binary"
    marker=$(ssh -i "$WORKDIR/ssh/toy-client" -o BatchMode=yes "${HOST_CHECK[@]}" -o ConnectTimeout=10 \
        "$VM_USER@$VM_IP" cat /var/lib/salmon-toy/provisioned 2>&1 | tail -1)
    echo "   /var/lib/salmon-toy/provisioned: $marker"
    # The remote `run up` streams its own report back over ssh, so the second
    # pass shows whether the VM side is idempotent too.
    if grep -qF 'Skip (Act {shorthand = \"file-contents\"' "$OUT/up-2.log"; then
        echo "   the remote pass skipped its own file node (the VM side is idempotent too)"
    fi
    if [[ $marker == *"$PROJECT"* ]]; then
        VERDICT+=("vm: the uploaded binary ran on the VM over the salmon CA")
    else
        VERDICT+=("vm: MARKER NOT FOUND on the VM ($marker)")
    fi
fi

# The secret is generated on this side and uploaded before the remote call;
# the witness is what the uploaded binary wrote after reading it, plus the
# file's owner and mode. Its contents are never fetched back.
if [[ $TIER -ge 2 ]]; then
    echo "== verify the VM read the secret delivered to it"
    secret_read=$(ssh -i "$WORKDIR/ssh/toy-client" -o BatchMode=yes "${HOST_CHECK[@]}" -o ConnectTimeout=10 \
        "$VM_USER@$VM_IP" cat /var/lib/salmon-toy/secret-read 2>&1 | tail -1)
    secret_stat=$(ssh -i "$WORKDIR/ssh/toy-client" -o BatchMode=yes "${HOST_CHECK[@]}" -o ConnectTimeout=10 \
        "$VM_USER@$VM_IP" sudo stat -c "'%U:%G %a'" /etc/salmon-toy/secret 2>&1 | tail -1)
    echo "   /var/lib/salmon-toy/secret-read: $secret_read"
    echo "   /etc/salmon-toy/secret:          $secret_stat"
    if [[ $secret_read == *"of a delivered secret for $PROJECT"* && $secret_stat == "root:root 600" ]]; then
        VERDICT+=("secret: delivered root:root 0600 and read by the uploaded binary")
    else
        VERDICT+=("secret: NOT DELIVERED OR NOT READ ($secret_read; $secret_stat)")
    fi
    if grep -q '^Skip .*secret:upload' "$OUT/up-2.log"; then
        echo "   the second pass skipped the upload (the remote file already matched)"
    fi
fi

# The peer has no external address, so the only witness of it being reachable
# on its declared internal one is what the VM fetched from it.
if [[ $TIER -ge 2 ]] && grep -q '"peerInternalIp"' "$DIRECTIVE"; then
    PEER_IP=$(field peerInternalIp)
    echo "== verify the VM reached its peer on $PEER_IP"
    for name in "$PREFIX-vm" "$PREFIX-peer"; do
        zone=$(field vmZone)
        nic=$(gcloud compute instances describe "$name" --zone "$zone" --project "$PROJECT" \
            --format='value(networkInterfaces[0].networkIP,networkInterfaces[0].accessConfigs[0].natIP)' 2>/dev/null || true)
        echo "   $name: internal, external = ${nic:-could not describe}"
    done
    reached=$(ssh -i "$WORKDIR/ssh/toy-client" -o BatchMode=yes "${HOST_CHECK[@]}" -o ConnectTimeout=10 \
        "$VM_USER@$VM_IP" cat /var/lib/salmon-toy/peer-reached 2>&1 | tail -1)
    echo "   /var/lib/salmon-toy/peer-reached: $reached"
    if [[ $reached == *"peer of $PROJECT"* ]]; then
        VERDICT+=("peer: the VM fetched the peer's page on its declared internal address")
    else
        VERDICT+=("peer: NOT REACHED on $PEER_IP ($reached)")
    fi
fi

# Tier 3 is only validated by what comes back *through* the balancer: a
# forwarding rule that exists in front of nothing answers 502 just as readily
# as a working one answers 200.
if [[ $TIER -ge 3 ]]; then
    echo "== verify the load balancer serves the VM"
    LB_IP=$(gcloud compute forwarding-rules describe "$PREFIX-lb-fw" --region "$REGION" --project "$PROJECT" --format='value(IPAddress)' 2>/dev/null || true)
    if [[ -z $LB_IP ]]; then
        VERDICT+=("lb: NO FORWARDING RULE ($PREFIX-lb-fw has no address)")
    else
        echo "   forwarding rule $PREFIX-lb-fw: http://$LB_IP/"
        # A backend is UNHEALTHY until it has passed its first health checks,
        # so this is a wait, not a probe: up to ~5 minutes.
        body=""
        for attempt in $(seq 1 30); do
            body=$(curl -sS --max-time 10 "http://$LB_IP/" 2>&1 || true)
            [[ $body == *"$PROJECT"* ]] && break
            [[ $attempt == 1 || $((attempt % 6)) == 0 ]] && echo "   still waiting for a healthy backend (attempt $attempt): ${body:0:80}"
            sleep 10
        done
        # The page is baked into the image and names it, so a body saying so
        # came out of the container; the project id alone would also be what
        # a VM provisioned by an older toy (a python unit) answers.
        if [[ $body == *"$PROJECT"*"in a container pulled from "*"/page:"* ]]; then
            VERDICT+=("lb: the balancer served the page from the VM's container")
        elif [[ $body == *"$PROJECT"* ]]; then
            VERDICT+=("lb: THE BALANCER SERVED A PAGE, BUT NOT THE CONTAINER'S (${body:0:120})")
        else
            # The usual cause is a firewall rule, and the health of the
            # backend says so more precisely than the response body does.
            gcloud compute backend-services get-health "$PREFIX-lb-backend" --region "$REGION" --project "$PROJECT" \
                --format='value(status.healthStatus[].healthState)' 2>&1 | sed 's/^/   backend health: /' || true
            VERDICT+=("lb: NOT SERVING (last response: ${body:0:120})")
        fi
        # With --dns-zone the toy points lb.DNS_NAME at the balancer. What the
        # zone holds is read here, not resolved: nothing resolves through a
        # zone the registrar does not delegate to.
        if [[ -n $DNS_ZONE && $DNS_ZONE != null ]]; then
            recorded=$(gcloud dns record-sets describe "lb.$DNS_ZONE." --zone "$PREFIX-zone" --type A --project "$PROJECT" --format='value(rrdatas)' 2>/dev/null || true)
            echo "   lb.$DNS_ZONE. A: ${recorded:-nothing}"
            if [[ $recorded == "$LB_IP" ]]; then
                VERDICT+=("dns: lb.$DNS_ZONE points at the balancer ($LB_IP)")
            else
                VERDICT+=("dns: lb.$DNS_ZONE DOES NOT POINT AT THE BALANCER (holds: ${recorded:-nothing})")
            fi
        fi
        # With --lb-https: the pieces are read back one by one, because the
        # last of them -- a certificate Google has actually issued -- only
        # happens when DNS_NAME is delegated to this zone's name servers, and
        # a run without that should still say which of the rest worked.
        if grep -q '"lbHttps":true' "$DIRECTIVE"; then
            echo "== verify HTTPS, the rules and the second backend service"
            HOST="lb.$DNS_ZONE"
            CERT="$PREFIX-lb-cert"
            AUTHZ="$CERT-${HOST//./-}"
            https_ip=$(gcloud compute forwarding-rules describe "$PREFIX-lb-https-fw" --region "$REGION" --project "$PROJECT" --format='value(IPAddress)' 2>/dev/null || true)
            if [[ -n $https_ip && $https_ip == "$LB_IP" ]]; then
                VERDICT+=("https: :443 and :80 share the reserved address ($LB_IP)")
            else
                VERDICT+=("https: FORWARDING RULES DISAGREE (:80 $LB_IP, :443 ${https_ip:-nothing})")
            fi
            map=$(gcloud compute url-maps describe "$PREFIX-lb-url-map" --region "$REGION" --project "$PROJECT" --format=json 2>/dev/null || true)
            if [[ $map == *"\"$HOST\""* && $map == *"/slow/*"* && $map == *"$PREFIX-lb-slow-backend"* ]]; then
                VERDICT+=("rules: the URL map routes $HOST, and /slow/* to the second backend service")
            else
                VERDICT+=("rules: THE URL MAP LACKS THE HOST OR PATH RULE (see: gcloud compute url-maps describe $PREFIX-lb-url-map)")
            fi
            timeout=$(gcloud compute backend-services describe "$PREFIX-lb-slow-backend" --region "$REGION" --project "$PROJECT" --format='value(timeoutSec)' 2>/dev/null || true)
            if [[ $timeout == 120 ]]; then
                VERDICT+=("timeout: the second backend service waits 120s")
            else
                VERDICT+=("timeout: NOT SET (the second backend service reports: ${timeout:-nothing})")
            fi
            authz_name=$(gcloud certificate-manager dns-authorizations describe "$AUTHZ" --location "$REGION" --project "$PROJECT" --format='value(dnsResourceRecord.name)' 2>/dev/null || true)
            authz_data=$(gcloud certificate-manager dns-authorizations describe "$AUTHZ" --location "$REGION" --project "$PROJECT" --format='value(dnsResourceRecord.data)' 2>/dev/null || true)
            published=$(gcloud dns record-sets describe "$authz_name" --zone "$PREFIX-zone" --type CNAME --project "$PROJECT" --format='value(rrdatas)' 2>/dev/null || true)
            echo "   authorization $AUTHZ wants: ${authz_name:-?} CNAME ${authz_data:-?}"
            if [[ -n $authz_data && $published == "$authz_data" ]]; then
                VERDICT+=("authorization: the zone holds the CNAME Certificate Manager asked for")
            else
                VERDICT+=("authorization: THE ZONE DOES NOT HOLD THE CNAME (holds: ${published:-nothing})")
            fi
            # Issuance takes minutes once the CNAME resolves publicly, and
            # never happens if the domain is not delegated: a bounded wait.
            state=""
            for attempt in $(seq 1 "${CERT_WAIT_ATTEMPTS:-30}"); do
                state=$(gcloud certificate-manager certificates describe "$CERT" --location "$REGION" --project "$PROJECT" --format='value(managed.state)' 2>/dev/null || true)
                [[ $state == ACTIVE || $state == FAILED ]] && break
                [[ $attempt == 1 || $((attempt % 6)) == 0 ]] && echo "   certificate $CERT: ${state:-not found} (attempt $attempt)"
                sleep 20
            done
            if [[ $state == ACTIVE ]]; then
                VERDICT+=("certificate: $CERT is ACTIVE")
                # --resolve, not the public name: the A record may not have
                # propagated, and what is under test is the balancer. No -k:
                # the certificate has to be valid for the name.
                body=$(curl -sS --max-time 10 --resolve "$HOST:443:$LB_IP" "https://$HOST/" 2>&1 || true)
                if [[ $body == *"$PROJECT"* ]]; then
                    VERDICT+=("https: the balancer served the VM's page over HTTPS, certificate verified for $HOST")
                else
                    VERDICT+=("https: NOT SERVING (last response: ${body:0:120})")
                fi
            else
                VERDICT+=("certificate: $CERT IS ${state:-MISSING}, not ACTIVE -- is $DNS_ZONE delegated to the zone's name servers? HTTPS was not probed")
            fi
        fi
    fi
fi

if [[ $KEEP == 1 ]]; then
    VERDICT+=("down: skipped (--keep); later: $BIN run down < $DIRECTIVE")
else
    if run_pass down down; then
        VERDICT+=("down: succeeded")
    else
        # Two node kinds cannot go down on a workstation, by design rather
        # than by accident: `deb` tears down with `apt-get remove`, which
        # needs root and would uninstall a system package salmon did not put
        # there; and `directory` refuses a non-empty directory, which the ssh
        # key dir always is because Keys.sshKey deliberately "keeps keys
        # around". Failing is the safe outcome for both.
        real=$(grep '^Failed ' "$OUT/down.log" | node_of | grep -Ev '^(deb|directory): ' || true)
        if [[ -z $real ]]; then
            VERDICT+=("down: succeeded except where it should not (apt-get remove needs root; ssh keys are kept on purpose)")
        else
            VERDICT+=("down: FAILED (see $OUT/down.log)")
        fi
    fi

    echo "== verify teardown"
    gone() { if "$@" >/dev/null 2>&1; then echo "   STILL PRESENT: ${*:2:4}"; return 1; fi; }
    leftovers=0
    if [[ $CREATES_PROJECT == 1 ]]; then
        state=$(gcloud projects describe "$PROJECT" --format='value(lifecycleState)' 2>/dev/null || echo ABSENT)
        echo "   project lifecycleState: $state"
        [[ $state == DELETE_REQUESTED || $state == ABSENT ]] || leftovers=1
    else
        gone gcloud storage buckets describe "gs://$PROJECT-$PREFIX" --project "$PROJECT" || leftovers=1
        gone gcloud iam service-accounts describe "$PREFIX-sa@$PROJECT.iam.gserviceaccount.com" --project "$PROJECT" || leftovers=1
        gone gcloud artifacts repositories describe "$PREFIX-repo" --location "$REGION" --project "$PROJECT" || leftovers=1
        if [[ -n $DNS_ZONE && $DNS_ZONE != null ]]; then
            gone gcloud dns managed-zones describe "$PREFIX-zone" --project "$PROJECT" || leftovers=1
        fi
        if [[ $TIER -ge 2 ]]; then
            gone gcloud compute instances describe "$PREFIX-vm" --zone "$(field vmZone)" --project "$PROJECT" || leftovers=1
            gone gcloud compute addresses describe "$PREFIX-ip" --region "$REGION" --project "$PROJECT" || leftovers=1
            gone gcloud compute firewall-rules describe "$PREFIX-ssh" --project "$PROJECT" || leftovers=1
        fi
        if [[ $TIER -ge 3 ]]; then
            gone gcloud compute forwarding-rules describe "$PREFIX-lb-fw" --region "$REGION" --project "$PROJECT" || leftovers=1
            if grep -q '"lbHttps":true' "$DIRECTIVE"; then
                gone gcloud compute forwarding-rules describe "$PREFIX-lb-https-fw" --region "$REGION" --project "$PROJECT" || leftovers=1
                gone gcloud compute target-https-proxies describe "$PREFIX-lb-https-proxy" --region "$REGION" --project "$PROJECT" || leftovers=1
                gone gcloud compute addresses describe "$PREFIX-lb-ip" --region "$REGION" --project "$PROJECT" || leftovers=1
                gone gcloud compute backend-services describe "$PREFIX-lb-slow-backend" --region "$REGION" --project "$PROJECT" || leftovers=1
                gone gcloud certificate-manager certificates describe "$PREFIX-lb-cert" --location "$REGION" --project "$PROJECT" || leftovers=1
            fi
            gone gcloud compute url-maps describe "$PREFIX-lb-url-map" --region "$REGION" --project "$PROJECT" || leftovers=1
            gone gcloud compute backend-services describe "$PREFIX-lb-backend" --region "$REGION" --project "$PROJECT" || leftovers=1
            gone gcloud compute instance-groups unmanaged describe "$PREFIX-ig" --zone "$(field vmZone)" --project "$PROJECT" || leftovers=1
            gone gcloud compute networks subnets describe "$PREFIX-proxy" --region "$REGION" --project "$PROJECT" || leftovers=1
        fi
        if [[ $TIER -ge 1 ]]; then
            gone gcloud run services describe "$PREFIX-hello" --region "$REGION" --project "$PROJECT" || leftovers=1
        fi
    fi
    if [[ $leftovers == 0 ]]; then VERDICT+=("teardown verified"); else VERDICT+=("teardown: LEFTOVERS FOUND"); fi
fi

echo "== verdict"
printf '   %s\n' "${VERDICT[@]}"
printf '%s\n' "${VERDICT[@]}" | grep -qE 'FAILED|RETRY|LEFTOVERS|NOT FOUND|NOT SERVING|NO FORWARDING RULE|re-applied$' && exit 1 || exit 0
