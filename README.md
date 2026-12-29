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
