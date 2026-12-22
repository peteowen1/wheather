# CLAUDE.md

R package; check with `devtools::test()` and `devtools::check()`.

## Gotchas

- The Parquet cache lives in the OS user-cache directory (`tools::R_user_dir("wheather", "cache")`, override with `options(wheather.cache_dir)`), not `~/.wheather/cache`. It is read with `arrow::ReadableFile`, not mmap, to avoid Windows file locking.
- data.table throughout; do not introduce dplyr. Scoring functions stay pure (no side effects) so they are easy to test.
- Open-Meteo is free and keyless: the `OPENWEATHER_API_KEY` in `.Renviron.example` is a leftover the code never reads.

## Batch Data Collection

See the `batch-data-collection` skill for the pipeline schedule, cache/release mechanics, progress accounting, and known pointer-staleness gotchas.

## Scoring

Scoring is v2: five components (temp, rain, sky, humidity, wind; cloud and sunshine were merged into "sky"), with NA scores renormalised across the rest. `inst/quarto/methodology.qmd` is outdated: the code (`R/score.R`) is authoritative.
