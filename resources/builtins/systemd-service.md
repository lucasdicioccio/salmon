# systemd service

Keeps a systemd service enabled and running from the unit it is given.

```haskell
systemdService reporter systemctl unitFile cfg
```

Defined in [`Salmon.Builtin.Nodes.Systemd`](../../salmon-ops/src/Salmon/Builtin/Nodes/Systemd.hs).

## Effect site

The node's `ref` is `systemd-unit`, keyed by the unit name. Two declarations with the same `ref` are the same effect site. If they differ, the last one wins and the other is reported `Conflicting`.

## check

Asks systemd whether the unit is active, enabled and loaded as written. Not as declared: `up` runs. In transition, or no answer from `systemctl`: `Unknown`, and nothing restarts on that.

## up

`systemctl daemon-reload` if systemd does not hold the unit as it is written, `enable` if its link is not there, then `restart`.

## down

While the unit file is there: `systemctl [--user] disable --now`, which stops the unit and removes its enable link. Once the file is gone (a second `run down`): `systemctl stop` only if the unit is active, and the `WANTEDBY.wants/UNIT` link removed only when it points at exactly this unit file. So a second `run down` succeeds and no enable link is left dangling. The unit file is its own node.

The node carries one note saying so. `stoppingOnDown reporter cfg` puts back the old `down` (a plain `systemctl stop`) and takes the note off.

## What it never shows

The unit file's body. The card shows the unit, its scope (system or user) and its unit directory.

## Its web UI card

The card is opt-in, attached per node. It is presentation only: it is left out of the node's representative, so adding it or dropping it restarts nothing.

```haskell
withCard (Cards.systemdService cfg) (systemdService reporter systemctl unitFile cfg)
```

The card is in [`Salmon.Builtin.Cards`](../../salmon-ops/src/Salmon/Builtin/Cards.hs). It shows the facts listed above, the last check in the node's own words, and what `up` and `down` do. It also links back to this page.

## Notes

A service whose *config file* changed is not restarted by this node alone: the check looks at the unit file. Use `systemdServiceWatching` with the files the service reads at start.

## Hardening

`Service`'s last field, `service_hardening`, is systemd's own sandboxing for the service (`ProtectSystem=`, `ProtectHome=`, `PrivateTmp=`, `NoNewPrivileges=`, `ReadWritePaths=`, `CapabilityBoundingSet=`, `RestrictAddressFamilies=`, `ProtectHostname=`, `PrivateIPC=`, `PrivateNetwork=`). Only the fields that differ from `noHardening` are written, at the end of `[Service]`, so a service declared with `noHardening` renders the unit it rendered before the field existed. Every existing declaration uses `noHardening`. Turning a directive on changes the unit file, which restarts the service: opt in per recipe, with a record update of `noHardening`.

## Network namespace

`Hardening`'s `harden_network_namespace_path` (`NetworkNamespacePath=`) makes the service join the network namespace a file names, such as `/run/netns/NAME` for one made by `ip netns add`. `Nothing`, the value in `noHardening`, writes nothing. The path must be absolute: systemd ignores a relative one with only a warning, and the service then starts in the host's namespace. The namespace must exist when the service starts, so the op that creates it must be a dependency of the service's node.
