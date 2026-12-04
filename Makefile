SHELL := /bin/bash
.DEFAULT_GOAL := test

# Live checks call the real providers and need the API keys: point LIVE_CONFIG at
# a private settings file ({"environment": {...}}) outside the repository.
LIVE_CONFIG ?=
live_config_required = @test -n "$(LIVE_CONFIG)" || { echo 'Set LIVE_CONFIG to a private settings file with the API keys.' >&2; exit 1; }

.PHONY: prepare native build test check live-check live-delivery-check package stage install portal-session activate activate-accounts install-account-routing config origin archive-legacy trace-carrier rollback-accounts rollback

prepare:
	./scripts/prepare-build.sh

native: prepare
	test -f .native/lib/libicuuc.a || ./scripts/build-icu.sh
	test -f .native/lib/libbaerbel-vad.a || ./scripts/build-vad.sh

build: native
	stack build --test --no-run-tests

test: native
	stack test

check: test
	.tools/hlint src app test Setup.hs
	haskell-language-server-wrapper typecheck src app test Setup.hs --cwd "$(CURDIR)"
	stack exec phone-assistant-server -- --check config/global.yaml test/fixtures/offline-check.json

live-check: build
	$(live_config_required)
	stack exec baerbel-live-check -- config/global.yaml "$(LIVE_CONFIG)" test/live/config.json

live-delivery-check: build
	$(live_config_required)
	stack exec baerbel-live-check -- delivery config/global.yaml "$(LIVE_CONFIG)" test/live/config.json

package: native
	./scripts/package-release.sh

stage: native
	./scripts/package-release.sh ../frontend

install:
	./scripts/deploy.sh stage-portal
	./scripts/deploy.sh activate-portal

portal-session:
	@./scripts/deploy.sh portal-session

activate:
	./scripts/deploy.sh activate

activate-accounts:
	./scripts/deploy.sh activate-accounts

install-account-routing: config

config:
	./scripts/deploy.sh install-account-routing

origin:
	./scripts/deploy.sh origin

archive-legacy:
	./scripts/deploy.sh archive-legacy

trace-carrier:
	./scripts/deploy.sh trace-carrier

rollback-accounts:
	./scripts/deploy.sh rollback-accounts

rollback:
	./scripts/deploy.sh rollback
