# Deployment

Deployment uses the existing SSH account `stefan@192.168.50.83`. Paths and host are fixed in the scripts; the Make targets take no configuration arguments. Haskell is active in the existing `phone-assistant.service`. Remote preparation and activation remain separate steps. Current verification evidence is recorded in [migration.md](migration.md).

Release `3b40818e…` from source `5849984` is active as of
2026-11-26. Bärbel uses Willow with a single identity line. Asterisk
requests the local Pro caller ID for UK handset calls. Both services were
active after cutover, and live FastAGI probes passed the Standard and Pro
admission checks. The carrier-presented CLI and fresh external screening
through both providers have yet to be observed.

## Check and package

`make check` validates the repository configuration for a test user database with placeholder keys; per-user settings live in the user database, and the server's private keys in the installed `global.yaml`. Shared settings live in `config/global.yaml`, with prompts in `config/instructions/<language>.yaml` and tool schemas and provider settings in `config/tools/`. `config/phone-numbers.json` supplies reference metadata. Synthetic TTS settings are separate in `test/live/config.json`, used only by the development checker.

```sh
make check
make live-check
make package
```

`make check` runs tests, including that configuration/native check, HLint and HLS. `make live-check` exercises configured providers and synthetic speech, including OAuth refresh and billed model/audio requests. It does not send messages or create calendar events. The separately requested `make live-delivery-check` sends one labelled self-email and creates, verifies and deletes one private test event each time it runs. See [live-checks.md](live-checks.md) for measured results.

Packaging requires committed source and writes `release/baerbel-linux-x86_64.tar.gz`. The archive contains production commands, global configuration, phone-number reference metadata, license notices and templates, with its source revision and platform recorded in `BUILD.txt`. Credentials, runtime state, the development checker and its TTS configuration stay outside the archive. Build products are kept outside Dropbox under `~/.cache/baerbel-hs/`; prerequisites are described in [the README](../README.md#development-checks) and [native/README.md](../native/README.md).

## Stage the portal release

```sh
make stage
```

This builds from the current workspace and packages the sibling `frontend/`
directory under `.portal-release/baerbel-linux-x86_64.tar.gz`.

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
PJSIP, AMI, AudioSocket, CDR and MixMonitor modules. Copy the built release,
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

For a complete installation, create the call-recordings and
incoming-events directories owned by Asterisk with group read access for
the Bärbel service. The regular `make config` deployment already prepares
these directories. Confirm registrations and make a Standard call, a Pro
owner call and a public call to the site’s forwarding route.

## Trace Asterisk routing

The Asterisk database key `baerbel/account-routing-trace` controls a
redacted trace of time, route and outcome at
`/var/lib/phone-assistant-incoming-events/account-routing.log`. Run
`sudo asterisk -rx 'database put baerbel account-routing-trace 0'` on the
miniserver to disable it.

Activation requires privileged access. No configuration conversion, upload or target binary check needs to be performed manually. See [migration.md](migration.md) for actual deployment status and [live-checks.md](live-checks.md) for provider, synthetic-session and verified real-call evidence.
