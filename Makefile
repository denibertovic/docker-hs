.PHONY: build generate repl test release help

.DEFAULT_GOAL = help

PROJECT_NAME ?= $(shell grep "^name" docker-engine.cabal | cut -d " " -f17)
VERSION ?= $(shell grep "^version:" docker-engine.cabal | cut -d " " -f14)
RESOLVER ?= $(shell grep "^snapshot:" stack.yaml | cut -d " " -f2)
GHC_VERSION ?= $(shell stack ghc -- --version | cut -d " " -f8)
ARCH=$(shell uname -m)

## Run build
build:
	@stack build

SPEC ?= spec/v1.44.yaml

## Regenerate src/Docker/Engine/{Types,Operations}.hs from the spec
generate:
	@stack build docker-engine-codegen
	@stack exec docker-engine-codegen -- $(SPEC) src/Docker/Engine

## Run repl
repl:
	@stack repl

## Run tests. Example RUN_INTEGRATION_TESTS=1 make test
test:
	@RUN_INTEGRATION_TESTS=1 stack test

## Cut new release
release:
	@stack build --haddock
	@stack sdist .
	@echo "\n\nDone. Now run: \n\nstack upload <path_to_tarball>\n"
	@echo "\nAnd: \n\ngit tag ${VERSION} && git push --tags\n"

## Show help screen.
help:
	@echo "Please use \`make <target>' where <target> is one of\n\n"
	@awk '/^[a-zA-Z\-0-9_]+:/ { \
		helpMessage = match(lastLine, /^## (.*)/); \
		if (helpMessage) { \
			helpCommand = substr($$1, 0, index($$1, ":")-1); \
			helpMessage = substr(lastLine, RSTART + 3, RLENGTH); \
			printf "%-30s %s\n", helpCommand, helpMessage; \
		} \
	} \
	{ lastLine = $$0 }' $(MAKEFILE_LIST)

