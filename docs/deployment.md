# Deployment

Deployment uses the existing SSH account `stefan@192.168.50.83`. Paths and host are fixed in the scripts; the Make targets take no configuration arguments. Haskell is active in the existing `phone-assistant.service`. Remote preparation and activation remain separate steps. Current verification evidence is recorded in [migration.md](migration.md).

Release `3b40818e…` from source `5849984` is active as of
2026-11-26. Bärbel uses Willow with a single identity line. Asterisk
requests the local Pro caller ID for UK handset calls. Both services were
active after cutover, and live FastAGI probes passed the Standard and Pro
admission checks. The carrier-presented CLI and fresh external screening
through both providers have yet to be observed.

## Check the build

Per-user settings live in the user database and the server's private keys live in the installed `global.yaml`. Shared settings live in `config/global.yaml`, with prompts in `config/instructions/<language>.yaml` and tool schemas and provider settings in `config/tools/`. `config/phone-numbers.json` supplies reference metadata.

```sh
make check
```

`make check` runs the test suite, HLint and Haskell Language Server diagnostics. See [the development prerequisites](../README.md#development-checks) and [native dependencies](../native/README.md).

## Stage the portal release

```sh
make stage
```

This builds from the current workspace and packages the sibling `frontend/`
directory in `.portal-release/baerbel-linux-x86_64.tar.gz`. The archive contains the server, the desktop authorization helper, `asteriskconfig`, the frontend, shared configuration, templates and license notices. `BUILD.txt` records the backend revision, toolchain and platform.

## Install the staged release

```sh
make install
```

This uploads the prepared archive and helpers over SSH and stages the checksum release under
`~/apps/baerbel/releases/`. It combines the release template with the private
installation section, stages `global.yaml` with mode `0600`, and runs the
target library and offline executable checks. All private data stays on the miniserver. Once these checks pass, the same
`make install` command requests sudo to activate the release.

Remote installation, target library/configuration/native checks and activation passed on 2026-11-25. Post-activation checks confirmed the installed Haskell executable, zero restarts, all three loopback listeners and active Asterisk. See [migration.md](migration.md) for the artifact, timings and verification limits.

The privileged part of `make install` checks Asterisk for active channels and refuses a busy cutover. The release is already staged under `/home/stefan/apps/baerbel`. This step installs the combined configuration at
`/etc/phone-assistant/global.yaml`, installs the `instructions/` and `tools/` directories alongside it, and repeats the executable's `--check` as
the service user. The release reads user state from PostgreSQL.

Activation applies the packaged dialplan and AMI templates from the private site YAML and PostgreSQL. It then writes `/etc/systemd/system/phone-assistant.service.d/zz-baerbel-haskell.conf`, reloads systemd and restarts the existing `phone-assistant.service`. The helper verifies both assistant and Asterisk are active, checks `/proc/MainPID/exe` against the installed executable, waits three seconds and verifies the same PID again. It also installs and starts `baerbel-portal.service` and checks the registration API over loopback.

Activation also installs `baerbel-backup.timer`, which dumps the database to
`/var/lib/phone-assistant/backups/baerbel-<date>.sql` every midnight and keeps two weeks.
To restore one into an empty `baerbel` database, run as the service user:

```sh
psql -X -1 -v ON_ERROR_STOP=1 -d baerbel -f /var/lib/phone-assistant/backups/baerbel-<date>.sql
```

The provider and notification workers use the user database. See
[migration.md](migration.md) for the record of real calls and production
checks.

## Install Asterisk settings

```sh
make config
```

The editable site file is `config/asterisk.yaml`. Keep its private copy
with the checkout. The Make target installs it under
`/etc/phone-assistant/` and runs the Haskell `asteriskconfig` executable
from the staged release. The executable reads the shipped templates and
the Bärbel database. It installs the generated files
in `/etc/asterisk/phone-assistant/` and adds the required module includes.
On a repeat apply it compares the bytes and leaves an up-to-date site
alone. Updates require idle Asterisk and save the replaced files privately.

### A different server

Install and start Asterisk with the stock module configuration and the
PJSIP, AMI, AudioSocket and CDR modules. Copy the built release,
the private site YAML and a PostgreSQL dump. Adjust the SIP
bind, advertised address, local network and handset ACL in the site YAML.
Provision Bärbel's shared credentials and service separately. The
Asterisk installer does not require a previous Bärbel dialplan.

The database `baerbel` belongs to the service user's PostgreSQL role. Root
gets its own role that works as the service's
(`GRANT <service user> TO root; ALTER ROLE root SET role = <service user>`),
so both connect with `dbname=baerbel` over the local socket.

From the unpacked release on that server:

```sh
sudo install -D -m 0600 config/asterisk.yaml /etc/phone-assistant/asterisk.yaml
sudo bin/asteriskconfig install /etc/phone-assistant/asterisk.yaml \
  dbname=baerbel config/asterisk \
  "$(sudo mktemp -d /var/backups/baerbel-asterisk.XXXXXXXX)"
```

For a complete installation, create the incoming-events directory owned by Asterisk
with group read access for the Bärbel service. The regular `make config` deployment prepares it. Confirm registrations and make a Standard call, a Pro
owner call and a public call to the site’s forwarding route.

## Trace Asterisk routing

The Asterisk database key `baerbel/account-routing-trace` controls a
redacted trace of time, route and outcome at
`/var/lib/phone-assistant-incoming-events/account-routing.log`. Run
`sudo asterisk -rx 'database put baerbel account-routing-trace 0'` on the
miniserver to disable it.

Activation requires privileged access. No configuration conversion, upload or target binary check needs to be performed manually. See [the migration record](migration.md) for deployment, provider and real-call evidence.
