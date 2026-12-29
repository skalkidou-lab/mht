# mht

`mht` derives weekly menopausal hormone therapy (MHT) exposure from the Swedish Prescribed Drug Register (LMED).

- It groups dispensed products by name.
- It estimates periods of use and corrects durations for products with unreliable recorded amounts.
- It bridges short gaps within a treatment level.
- It classifies exposure under the definitions used in the Skalkidou-lab MHT studies.
- It describes selected PRE2DUP exposure columns from `add_lmed_v20261218()`.

`mht` accepts a `data.table` with one row per person and week. It depends on `swereg` to estimate periods of use with PRE2DUP.

## Installation

```r
pak::pak("skalkidou-lab/mht")
```

## Documentation

[`describe_lmed_v20261218()`](https://skalkidou-lab.github.io/mht/articles/lmed-v20261218.html) returns variable definitions, methods text, a category table, a figure and references.

[Package reference](https://skalkidou-lab.github.io/mht/reference/index.html)

## Migration from swereg

The MHT code was previously part of `swereg`. Two renames happened since then,
so the map below carries three columns. Use the rightmost column.

| swereg (removed) | mht 26.7.31 | mht 26.7.31.1 |
|---|---|---|
| `x2023_mht_add_lmed()` | `x2023_add_lmed()` | `mht::add_lmed_v20230509` |
| `x2026_mht_add_lmed()` | `x2026_add_lmed()` | `mht::add_lmed_v20250909` |

Arguments and return values are unchanged at every step. Only the names moved.

The `v<YYYYMMDD>` suffix is the date the **methodology** was created, not the
study year and not the release date. See `NEWS.md` for the evidence behind each
date.

## License

MIT. See `LICENSE`.
