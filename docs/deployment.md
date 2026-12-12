# Deployment

Run `make check`, `make stage` and `make install` from the backend checkout.
The phone service and portal deploy together, including changes to the
sibling `frontend/` directory. Changes to documentation or the
[function map](../architecture/README.md) need no deployment.
See [release 8a412acf](migration.md#release-8a412acf) for the last verified installation.

## Check the build

Per-user settings live in the user database and the server's private keys live in the installed `global.yaml`. Shared settings live in `config/global.yaml`, with prompts in `config/instructions/<language>.yaml` and tool schemas and provider settings in `config/tools/`. `config/phone-numbers.json` supplies reference metadata.

```sh
make check
```

`make check` runs HLint first, then the Stack test suite and Haskell Language Server diagnostics.
The tests start a temporary PostgreSQL cluster on a local socket.
See the [development prerequisites](../README.md#development-checks).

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

`make install` uses the archive from the last `make stage`. It uploads the archive
and [deployment helper](../scripts/remote-deploy.sh) to `stefan@192.168.50.83`.

1. **Prepare.** The helper unpacks the archive under `~/apps/baerbel/releases/<sha256>/`,
   merges the release configuration with the private installation settings and
   runs `phone-assistant-server --check`. Opening PostgreSQL through
   [`withDatabase`](../src/Baerbel/Runtime/Store/Database.hs) applies
   [the schema](../config/schema.sql) during this step, before service activation.
   A successful check updates the `staged` symlink.
2. **Activate.** The same command requests sudo and refuses to switch while
   Asterisk has active calls. It stops the phone service, applies the Asterisk
   templates using the installed site settings and PostgreSQL roster, and
   repeats `--check` as the service user. It installs `/etc/phone-assistant/global.yaml`
   with mode `0600`, updates the systemd override and starts the phone service.
3. **Verify.** The helper checks Asterisk, the phone service and the running
   executable, then checks the phone process again after three seconds.
   It restarts `baerbel-portal.service` and requests `/api/registration-options`
   over loopback.

To verify which release is running, compare the archive digest with the
last directory in each service's `WorkingDirectory`. Both should match.

```sh
sha256sum .portal-release/baerbel-linux-x86_64.tar.gz
ssh stefan@192.168.50.83 'systemctl show phone-assistant.service baerbel-portal.service -p Id -p ActiveState -p WorkingDirectory'
```

## Database backups

Activation also installs `baerbel-backup.timer`, which dumps the database to
`/var/lib/phone-assistant/backups/baerbel-<date>.sql` every midnight and keeps two weeks.
To restore one into an empty `baerbel` database, run as the service user:

```sh
psql -X -1 -v ON_ERROR_STOP=1 -d baerbel -f /var/lib/phone-assistant/backups/baerbel-<date>.sql
```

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
