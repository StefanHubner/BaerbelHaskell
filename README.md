# Bärbel in Haskell

Bärbel handles owner calls, screens callers, and runs errands from email or phone. The phone service and the account portal use the same Haskell library and PostgreSQL database.

[Function map](architecture/README.md) · [Linked SVG](architecture/BAERBEL_SYSTEM_ARCHITECTURE.svg) · [Module overview](docs/architecture.md) · [Network interfaces](docs/interfaces.md) · [Features](docs/features.md)

## Development checks

Use GHCup and the Stack resolver in `stack.yaml`. The tests create a temporary PostgreSQL cluster using the installed server tools and a local socket. The Stack cradle in `hie.yaml` covers the library, the three executables and the tests. Use HLS for the project's GHC version. Compiler warnings are configured in `package.yaml`.

```sh
make prepare
stack install hlint --local-bin-path .tools
make check
```

`make check` runs HLint first, then the Stack suite and HLS diagnostics for the Haskell files present in `src`, `app` and `test`. Use `make test` for the suite alone. The [architecture checks](test/ArchitectureSpec.hs) enforce the Core and Runtime boundary. Write Haskell without `do` notation and keep pure decisions in Core.

## Configuration and execution

The [configuration reference](docs/configuration.md) covers shared settings in `config/global.yaml`, wording in `config/instructions/`, provider definitions in `config/tools/` and reference data in `config/phone-numbers.json`. Private installation settings live on the server. PostgreSQL holds accounts and service state. Startup applies [the shared schema](config/schema.sql).

- `phone-assistant-server CONFIG` runs the phone service. Its `--portal CONFIG FRONTEND` mode serves the account pages and API and runs the billing and email workers. `--check CONFIG` checks configuration, account settings and audio dependencies without contacting providers.
- `asteriskconfig` prepares, installs or restores Asterisk configuration. See [Asterisk settings](docs/deployment.md#install-asterisk-settings).
- `phone-assistant-gmail-auth GLOBAL_CONFIG --client-secrets FILE` starts a real Google consent flow.

See [registration and billing](docs/registration-backend.md#revolut-card-payments), [task call limits](docs/task-matrix.md#call-policy), [telephone metadata](native/README.md) and the [source inventory](docs/source-inventory.md).

## Release and deployment

From this directory, build the archive and then install it during an idle window.

```sh
make stage
make install
```

`make stage` packages the current backend and sibling `frontend/` into `.portal-release/baerbel-linux-x86_64.tar.gz`. `make install` uploads and checks that archive, then requests sudo to activate the phone service and portal. Documentation and diagram changes alone need no deployment.

[Deployment procedure](docs/deployment.md) · [Release and call verification](docs/migration.md)
