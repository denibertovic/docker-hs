# CHANGELOG

## 0.1.0.0 (unreleased)

First release as `docker-engine`, forked from `docker` 0.7.0.1.

- New `Docker.Engine`: every operation (`Docker.Engine.Operations`) and type
  (`Docker.Engine.Types`) of the Engine API v1.44, generated from its Swagger
  definition (`spec/`) by `codegen`; a client over a unix socket or HTTP
  that throws `DockerError` (`Docker.Engine.Client`); and readers of
  multiplexed output and JSON progress lines (`Docker.Engine.Stream`). The
  hand-written `Docker.Client.*` API is unchanged. Every failure of it is a
  `DockerError`; the request machinery is in `Docker.Engine.Internal`, which
  is not part of the stable API.
- Query and header parameters that hold JSON are typed: `buildargs` and
  `labels` (`Map Text Text`), `cachefrom` (`[Text]`), `outputs` (`[Value]`),
  `X-Registry-Auth` (`AuthConfig`) and `X-Registry-Config`
  (`Map Text AuthConfig`), as `filters` was.
- A record built from another by `allOf` shares its nested types: `HostConfig`
  and `ContainerUpdateRequest` use `ResourcesUlimitsItem` and
  `ResourcesBlkioWeightDeviceItem` instead of copies of their own.
- `Client` is abstract, built only by `unixClient`, `httpClient`,
  `clientWithManager` and `clientFromEnv`, which parse its URL once and
  throw a `DockerConfigError` for one that is not; `withApiVersion` changes
  the version it asks for.
- Streamed answers are a `StreamResponse` and uploads a `Body`, not
  http-client's types, and the unix socket connects through http-client's
  public API only.
- `DockerError` names the request of each failure, has a readable
  `displayException`, and no partial fields (`DockerStatusError` replaces
  the `DockerError` constructor; `dockerErrorStatus` gives its status).
  `DockerConnectionError` holds the cause as a `SomeException`, and covers
  only the library's own sending and reading: an exception that a streaming
  callback throws passes through unchanged.
- Enums compare by their text, so a known value built with `...Other`
  equals its constructor; `...ToText` and `...FromText` convert them.
- The generated records have strict fields.
- `CPP` is on only in the modules that use it.
- Builds with GHC 9.6, 9.8 and 9.10, each tested in CI.
- The package is licensed `BSD-3-Clause AND Apache-2.0`, for the spec's
  documentation in the generated modules; Moby's `NOTICE` is included.

- Rename the package to `docker-engine`; the modules keep their `Docker.Client` names.
- Build with GHC 9.10 (Stackage LTS 24): mtl 2.3 and text 2.1 imports, and
  `crypton-x509*` in place of the unmaintained `x509*` packages.
- Speak Docker Engine API `v1.44` by default instead of `v1.24`, which Docker 29 rejects.
- Make the fields that API 1.44 removed optional: `imageVirtualSize`, and the
  top-level `NetworkSettings` address fields (now under `networkSettingsNetworks`).
- Integration tests follow a `unix://` `DOCKER_HOST`, and their test image runs on arm64.
- PVP version bounds on every dependency, and drop the unused ones
  (conduit-combinators, containers, monad-control, resourcet, temporary, transformers-base).

## 0.6.0.6 (2021-11-07)

- Bump http-client version.

## 0.6.0.5 (2021-01-24)

- Bug fix for PortBinding's FromJSON instance.

## 0.6.0.4 (2020-04-01)

- Bug fix for Bind's ToJSON instance.

## 0.6.0.3 (2020-02-17)

- Support for ghc 8.8.2.
- Bump dependency version. 
- Use MonadFail for later versions.

## 0.6.0.1 (2019-05-23)

- Support ghc 8.6.4.
- Bump containers version.

## 0.6.0.0 (2018-06-28)

- Rename DeleteOpts to ContainerDeleteOpts.
- Implement image deletion.
- Bump aeson version.
- Implement network aliases.
- Implement creating/deleting networks.

## 0.5.1.1 (2018-03-09)

- Bump aeson version.

## 0.5.1.0 (2018-02-23)

- Support http-conduit-2.3.0.
- Bump http-types versions.

## 0.5.0.1 (2018-01-26)

- Bumps upper bound for http-types (properly this time).

## 0.5.0.0 (2018-01-24)

- Added (some) contribution and general docs
- Fix case when stopping non-existent container
- Added more integration tests
- Fixed error while parsing list container endpoint output
- Changed State/Status data type (related to the above fix)
- Added tests against different docker version to travis CIA
- Fixed EnvVar JSON encoding
- Fixed NetworkMode parsing
- Allow http-types 0.11

## 0.4.1.1 (2017-10-16)

- Small change to add env var for skipping integration tests.
  This is mostly to avoid running those on stackage.

## 0.4.1.0 (2017-10-04)

- Relaxed aeson, tls and time upper bounds


## 0.4.0.2 (2017-09-19)

- Support LTS 9.4

## 0.4.0.1 (2017-06-29)

- fixes omKillDisable parsing from json
- adds Entrypoint data type and tests edge cases
- more tests
- small comsmetic changes

## 0.4.0.0 (2017-03-20)

- Adds streaming support via conduits (changes API a bit hence the major version release)
- Added support for streaming log output
- Added support for pulling images from the hub (and streaming the output)

## 0.3.0.1 (2016-09-07)

- Small cosmetic changes and marking OVERLAPPING instance

## 0.3.0.0 (2016-09-06)

Major rewrite

## 0.2.0.4 (2016-02-11)

- Adds function for getting all containers and images

## 0.2.0.3 (2015-10-22)

- Adds SSL support for talking to the docker daemon

