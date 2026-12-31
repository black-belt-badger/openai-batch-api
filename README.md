# openai-batch-api

Pure Haskell models for OpenAI Batch jobs and Responses JSONL. The contract
and package boundaries are recorded in [Responses API #93](https://github.com/black-belt-badger/openai-responses-api/issues/93#issuecomment-8185046098).

Import `OpenAI.Batch` for typed operations, request parts and job replies.
Import `OpenAI.Batch.JSONL` for Responses inputs, result decoding and correlation
by custom ID. Decode each output/error file separately to retain its identity
when reporting line errors, then pass the combined rows to `reconcile`.
Files calls belong to the Batch client.

Run `stack test` with the checked-in dependency lock. With dependencies already
cached on Linux, `unshare -Urn stack test --no-install-ghc` runs the suite without
network access. The public usage example is compiled as part of the fixture suite.

## Verify the source archive

The 0.2.0.0 Batch API uses the Responses API 0.2 series. Stack pins the landed
[Responses source](https://github.com/black-belt-badger/openai-responses-api/tree/cd2193565f5e5a65803978e956c91f1580c418f4)
and enables warnings as errors. A normal Cabal build uses `-Wall`; pass
`-fstrict` to enable `-Werror`.

Use GHC 9.10.3, a cached Cabal index and cached third-party dependencies.
Run `cabal check` and `cabal sdist --output-directory "$release_dir"` with
`release_dir` set to a fresh absolute directory outside the checkout.
Unpack the Batch API archive there and copy the accepted
`openai-responses-api-0.2.0.0.tar.gz` into the same directory. Check its
SHA-256 before building.

```text
504f287e4489fd6388d0e899a7b739d4b7a7ba16611be72691e82970652a0e52
```

Create `cabal.project` in the release directory with these two package inputs.

```cabal
packages: openai-batch-api-0.2.0.0/
          openai-responses-api-0.2.0.0.tar.gz
```

Run the following from the release directory with credentials removed.
The fixture suite compiles the public usage example and checks Batch jobs,
JSONL framing, and Responses result decoding. The archive must include the
MIT license, README, both public modules and the synthetic fixtures.

```sh
unshare -Urn env -u OPENAI_API_KEY -u OPENAI_RUN_LIVE sh -ec '
  cabal build --offline openai-batch-api:lib:openai-batch-api
  cabal test --offline openai-batch-api:test:fixtures --test-show-details=direct
  cabal haddock --offline openai-batch-api:lib:openai-batch-api
'
```
