# hask-arrow

## Goal

Process large parquet files (NYSE tick data, billion-row taxi datasets) in Haskell. Requirements:
- **Parquet I/O** — native read/write via Arrow's `parquet::arrow` API
- **Streaming** — RecordBatch-level iteration, never load the whole file
- **Bounded memory** — process billion rows in constant space
- **Fast** — Arrow's SIMD-optimized C++ compute kernels, not pure Haskell

## Decision

- **`Col` operations are wrapped in `unsafePerformIO`** — they are pure (immutable arrays in, new array out) and IO is
  only an FFI artifact; because wrapping lets `Col` have `Num`/`Eq`/`Ord` instances.

## Build

```
cabal build      # needs libarrow, libarrow_compute, libparquet
cabal test        # smoke tests
```
