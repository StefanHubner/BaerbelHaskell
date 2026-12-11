SHELL := /bin/bash
.DEFAULT_GOAL := test

.PHONY: prepare test check stage install portal-session config

prepare:
	./scripts/prepare-build.sh

test: prepare
	stack test

check: test
	.tools/hlint src app test
	haskell-language-server-wrapper typecheck src app test --cwd "$(CURDIR)"

stage:
	./scripts/package-release.sh ../frontend

install:
	./scripts/deploy.sh stage-portal
	./scripts/deploy.sh activate-portal

portal-session:
	@./scripts/deploy.sh portal-session

config:
	./scripts/deploy.sh install-account-routing
