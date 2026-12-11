SHELL := /bin/bash
.DEFAULT_GOAL := test

.PHONY: prepare native test check stage install portal-session config

prepare:
	./scripts/prepare-build.sh

native: prepare
	test -f .native/lib/libicuuc.a || ./scripts/build-icu.sh
	test -f .native/lib/libbaerbel-vad.a || ./scripts/build-vad.sh

test: native
	stack test

check: test
	.tools/hlint src app test Setup.hs
	haskell-language-server-wrapper typecheck src app test Setup.hs --cwd "$(CURDIR)"

stage: native
	./scripts/package-release.sh ../frontend

install:
	./scripts/deploy.sh stage-portal
	./scripts/deploy.sh activate-portal

portal-session:
	@./scripts/deploy.sh portal-session

config:
	./scripts/deploy.sh install-account-routing
