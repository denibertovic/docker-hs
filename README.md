# docker-engine

A Haskell client for the Docker Engine API, over the unix socket or TCP.

This is a maintained fork of [docker-hs](https://github.com/denibertovic/docker-hs)
(the `docker` package on Hackage), which has had no release since 2022. It
builds with current GHC (9.10) and talks to current Docker (29), which no
longer accepts the API versions the original package spoke. The aim is to hand
these changes back as the `docker` package once its maintenance can be taken
over.

## Current state

The client speaks Docker Engine API `v1.44` by default (set `apiVer` in
`DockerClientOpts` to change it). Docker 29 rejects anything older than its
minimum API version, which is 1.44 by default.

## Usage

`Docker.Engine` has every operation and type of the Engine API v1.44,
generated from Docker's Swagger definition in [`spec/`](spec):

```haskell
import Docker.Engine

main :: IO ()
main = do
  client <- clientFromEnv -- DOCKER_HOST, else /var/run/docker.sock
  created <- containerCreate client
    mkContainerCreateRequest
      { containerCreateRequestImage = Just "alpine:3"
      , containerCreateRequestCmd = Just ["echo", "hello"]
      }
    mkContainerCreateParams
  let cid = containerCreateResponseId created
  containerStart client cid mkContainerStartParams
  _ <- containerWait client cid mkContainerWaitParams
  output <- containerLogs client cid mkContainerLogsParams {containerLogsParamsStdout = Just True}
    (readFrames . responseBody)
  print output -- [(Stdout,"hello\n")]
  containerDelete client cid mkContainerDeleteParams
```

- An operation is a function named after its operation id (`containerCreate`
  for `ContainerCreate`). Its path parameters come first, then its body, then
  a record of its query and header parameters.
- A record's fields are prefixed with its name. A field the definition does
  not require is a `Maybe`, and `mk...` gives a record with only its required
  fields set, to fill in with record update syntax.
- A string enum has an `...Other Text` constructor for values a newer daemon
  sends.
- An answer outside 2xx (and 304) is thrown as a `DockerError`.
- An operation that streams its answer (logs, attach, pull, build, events,
  stats) hands it to a callback; `Docker.Engine.Stream` reads multiplexed
  output (`readFrames`) and JSON progress lines (`readJsonLines`,
  `progressError`).

The older `Docker.Client` API of the `docker` package is still here,
unchanged.

Run `make generate` after changing the spec or the generator.

## Documentation

The API-documentation is available at
[Hackage](https://hackage.haskell.org/package/docker-engine). There are also some
usage-examples in the main library source file,
[`Client.hs`](src/Docker/Client.hs).

## Contributing

Please see [CONTRIBUTING.md](CONTRIBUTING.md).

### Project Setup

For working on the library, you need the Haskell Tool Stack installed (see [the
Haskell Tool Stack
website](https://docs.haskellstack.org/en/stable/install_and_upgrade/)). You
also need `make` to use the `Makefile` included in the project. Run `make help`
to see the available commands (for building, running the tests and releasing).

### Tests

Tests are located in the `tests` directory and can be run with `make test`. This
only runs the unit tests.

To run integration tests, you need a running Docker. They use the socket a
`unix://` `DOCKER_HOST` names, else `/var/run/docker.sock`. Set the environment
variable `RUN_INTEGRATION_TESTS`, i.e. `RUN_INTEGRATION_TESTS=1 make test`. They
build a `docker-hs/test` image and create and remove their own containers and
networks.
