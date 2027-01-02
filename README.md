# OpenAI Moderations protocol

`openai-moderations-api` exposes `OpenAI.Moderations` for JSON bodies for
`POST /v1/moderations`. Construct requests with `mkRequest`, choosing
`SingleText`, `TextBatch`, or `Multimodal`. The latter two take a
`NonEmpty` collection. Pass `Nothing` to omit the model and use the service
default, or `Just` a model ID to select it explicitly. Image URLs and data
URLs are opaque strings.

Use Aeson to encode a request or read a scripted request. Use
`decodeResponseFor` with that request to decode a complete reply and verify
its result count. Each text batch item gets a result in input order. A single
text or a collection of tagged parts gets one result. Read the required
category observations with `resultCategories`. Flags, exact scores, and
applicability are independent. In particular, `Unsupported` means the
reply lists no applicable input types for the category. A zero score in
that case conveys no safety conclusion. Only the two illicit flags may be
null. JSON round trips preserve extensions, including future category
fields and modality strings.

The package covers ordinary text and image inputs. Audio, streaming, Batch
and restricted single-image classification are outside this scope.

## Optional HTTP client

Depend on `openai-moderations-api:{openai-moderations-api,client}` to import
both the protocol and `OpenAI.Moderations.Client`. The client is a public
sublibrary in this package, so both components share a version. The default
library retains its protocol-only dependencies.

`submit` takes a validated request. `submitJSON` first decodes scripted input
and rejects invalid requests before opening a connection. With a TLS manager
that verifies the server certificate, `openAIClient` sends to the fixed OpenAI
HTTPS endpoint. Pass the caller's token explicitly. For local checks,
`loopbackClient` uses IPv4 loopback, without proxy or authorization.

The client disables redirects, bounds response bodies to 8 MiB after
decompression and applies a 15-second deadline to the complete hosted
exchange. Loopback takes an explicit deadline in microseconds. Errors distinguish invalid requests,
incompatible replies, deadlines, large replies, rate limits, other statuses
and transport failures. Errors omit authorization and payloads.

`examples/Client.hs` builds against both public components and submits a
synthetic mixed text and image request to a local fixture peer. With the
client example installed, run `moderation-client-example LOOPBACK_PORT`
against a peer returning `test/fixtures/mixed-reply.json` for
`POST /v1/moderations`. It prints `[False]`.

## Local checks

Use GHC 9.10.3 and Cabal 3.16.1.0 with a populated Cabal package cache for
the index state in `cabal.project`. The package pins Aeson 2.2.5.1. To
prepare an empty cache on a connected build machine, run `cabal update`
and `cabal build --enable-tests --only-dependencies` before testing.

```sh
cabal check --ignore=license-none
cabal test --offline --test-show-details=direct
cabal sdist
```

The draft has no declared license. The check suppresses only Cabal's
Hackage license-policy error.

## Scripted consumer

`examples/Main.hs` is a standalone consumer. To build it against the
candidate archive, unpack the sdist and copy the example to a separate
directory outside the unpacked source tree. Give that directory this
`replay.cabal` and a `cabal.project` with
`packages: . /absolute/path/to/openai-moderations-api-0.1.0.0` and
`index-state: 2026-12-30T20:00:00Z`.

```cabal
cabal-version: 3.0
name: replay
version: 0.1.0.0
executable replay
  main-is: Main.hs
  default-language: Haskell2010
  build-depends: base, aeson ==2.2.5.1, bytestring, text, openai-moderations-api
```

Run `cabal run --offline replay -- REQUEST.json REPLY.json`, using any of
the paired synthetic JSON files in `test/fixtures` from the archive. The
mixed fixture prints `violence text image` and the image fixture prints
`harassment unsupported`.

## Wire reference

The fixtures are synthetic and follow the offline scope for issue #1.
The schema baseline is OpenAI OpenAPI revision
`8485dc76e807cb2a35b6aa1dee6843ae8f73286e` and the 1 January 2027 Create
Moderation reference Markdown has SHA-256
`ce70d4fa01ab8e51ae3ebd5a96830c067103ea38de72508cffcb1cc68bfcf02f`.
