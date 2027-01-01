# Moderation replay

Replay saved moderation request and reply JSON with GHC 9.10.3 and
Cabal 3.16.1.0. The CLI reads local files and uses the protocol library
to validate the reply against its request. It prints each result in input
order, followed by its categories and applicable input types. Categories
without applicable input types appear as `unsupported`. Invalid or unreadable
files produce a short error on stderr and a nonzero exit code.

From the repository root, with the project dependencies available in Cabal's
cache:

```sh
cabal run --offline exe:moderation-demo -- replay \
  demo/test/fixtures/mixed-request.json demo/test/fixtures/mixed-reply.json
```

To install from source archives, unpack the protocol and demo archives into
a clean directory and create a `cabal.project` there:

```cabal
packages: openai-moderations-api-0.1.0.0 moderation-demo-0.1.0.0
index-state: 2026-12-30T20:00:00Z
```

With a prepopulated Cabal cache and no ambient GHC package environment, run:

```sh
GHC_ENVIRONMENT=- cabal install --offline exe:moderation-demo \
  --installdir="$PWD/bin" --install-method=copy
```

The installed binary accepts absolute fixture paths from any working
directory. Each of the four fixture pairs has a full expected stdout file
named `*-reply.golden`. The demo carries copies of the synthetic protocol
fixtures so its source archive can be tested independently.

The private loopback test uses an ephemeral IPv4 loopback port and a fixed
synthetic header. The executable has no HTTP dependencies. Run verification
in a network namespace with only loopback enabled, as CI does. Each HTTP
exchange has a 500 ms response timeout and a 2 second overall transport
deadline. The suite has a 10 second deadline and records the request count for each case.
