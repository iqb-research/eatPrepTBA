# Synthetic metadata export benchmark

Run the same script in separate R processes against the desired package checkouts:

```sh
Rscript inst/benchmarks/metadata-export.R /path/to/main 300 main-300.rds
Rscript inst/benchmarks/metadata-export.R /path/to/pr 300 pr-300.rds
```

Requires `pkgload` and `testthat` plus the package dependencies. The script creates
synthetic units with one item, one unit selection and one item selection. It uses
the respective version's raw parser before timing. Profile/vocabulary resources
are already available in memory: main receives a prepared profile via a mock;
the new implementation receives a complete snapshot. HTTP requests are blocked.
No Studio data or credentials are used.

One warmup is excluded, followed by three repetitions (optional fourth argument).
The RDS contains individual elapsed times, their median and object sizes. For the
snapshot implementation, compatibility is also measured separately and an Rprof
file is written beside the RDS. Object sizes are not peak memory. Run comparisons
on the same machine and R version without competing benchmark processes.

The implementations intentionally produce different output schemas: the new
version retains original sources and status/detail tables and resolves current
codes. This benchmark measures their complete export costs; it does not claim
that the extra behavior is free, or set a production latency guarantee.
