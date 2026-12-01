# The original

`bici-O-matic.ml` is the original program, kept exactly as it was. I wrote it at university long ago, in Caml Light. It tracks the customers and the operations of a bike shop, and its interface text is in Spanish.

The repository exists just to keep this file. Next to it sits a from-scratch rewrite in OCaml 5 that does the same job with the same saved file format. I had fun overengineering the rewrite: it has module interfaces, four test suites, result types instead of exceptions, and atomic saves.

The original uses exceptions for control flow, keeps everything in one file, and has a pattern matcher written by hand. The rewrite kept the pattern matcher, and rethought the rest.
