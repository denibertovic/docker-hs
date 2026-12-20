# The Docker Engine API spec

`v1.44.yaml` is the Swagger 2.0 definition of the Docker Engine API v1.44,
as published at <https://docs.docker.com/reference/api/engine/version/v1.44.yaml>.
It is part of the [Moby project](https://github.com/moby/moby) and is
distributed under the Apache License 2.0 ([LICENSE](LICENSE), with Moby's
[NOTICE](NOTICE)). The generated modules carry its descriptions as their
documentation, so the package is licensed `BSD-3-Clause AND Apache-2.0`.

One change was made to it: the example swarm unlock key in two response
examples is replaced with `SWMKEY-1-EXAMPLE`, since GitHub's push protection
takes it for a secret. Examples do not affect the generated code. The file as
published has SHA-256
`97340315af1e1a957cd8e163e887cba11aaaf9d58bc6705d9da180ad76e5569f`.

`src/Docker/Engine/Types.hs` and `src/Docker/Engine/Operations.hs` are
generated from it by [`codegen`](../codegen): run `make generate` after
changing either. CI fails when the committed modules differ from what the
generator makes.

The spec cannot say which operations stream their answer as JSON messages
(pulling, building, events, stats) or which are not plain HTTP (the
websocket attach, the build session): `codegen/app/Operations.hs` lists them.

To move to another API version, add its spec here, point `SPEC` in the
Makefile at it, regenerate, and change `defaultApiVersion` in
`src/Docker/Engine/Client.hs`.
