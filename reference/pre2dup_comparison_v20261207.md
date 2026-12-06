# Compare MHT category weeks and approaches without and with PRE2DUP, 2026-12-07

Returns the four tables of \`pre2dup_comparison_v20261206()\`, from
\`add_lmed_v20261207()\` and the design of 2026-12-07. The
\`provenance\` table also gives the purchases of all PRE2DUP groups, and
the purchases of all groups that match no design row.

## Usage

``` r
pre2dup_comparison_v20261207(
  lmed,
  hosp,
  ids,
  pre2dup_categories,
  min_cell = 10
)
```

## Arguments

- lmed:

  A \`data.table\` of dispensed prescriptions, as for
  \`add_lmed_v20261206()\`, with the person identifier in \`lopnr\`. The
  function does not change \`lmed\`.

- hosp:

  A data frame of hospital stays with the columns \`lopnr\`, \`indatum\`
  and \`utdatum\`, each of class \`Date\`. It MAY have no rows.

- ids:

  The person identifiers of the grid. A vector with one or more values,
  no \`NA\` and no value twice.

- pre2dup_categories:

  A character vector of the categories that take PRE2DUP, as for
  \`add_lmed_v20261206()\`. It has no default.

- min_cell:

  The smallest count that a released cell needs. One positive number.

## Value

A named list of four \`data.table\`s: \`category\`, \`approach\`,
\`agreement\` and \`provenance\`.

## Details

The grid, the definitions, the checks and the rules that mask small
cells are those of \`pre2dup_comparison_v20261206()\`. The function
calls \`add_lmed_v20261207()\` on the grid, with \`id_name = "lopnr"\`
and \`create_rd = FALSE\`.

\`provenance\` gives two more keys, after \`n_hosp_stays_used\`:

- \`n_purchases_all\` is the sum of \`n_purchases\` over every PRE2DUP
  group. It counts the purchases of \`swereg::add_rxpre2dup()\`.
  \`swereg\` counts them after it drops each row with an invalid
  \`fddd\` or \`antal\` and adds the same-day purchases of a package
  together.

- \`n_unmatched_all\` is the number of those purchases that match no row
  of the design. \`swereg::add_rxpre2dup()\` gives them the duration of
  its ATC-level rule.

The function sums both totals over the counts of each group before it
masks them. Then each total is masked below \`min_cell\`, like every
count. \`1 - n_unmatched_all / n_purchases_all\` is the package coverage
of all groups together.

## See also

[`pre2dup_comparison_v20261206`](https://skalkidou-lab.github.io/mht/reference/pre2dup_comparison_v20261206.md),
which gives every rule.
[`add_lmed_v20261207`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261207.md),
which builds the two sets.

## Examples

``` r
# \donttest{
library(data.table)

# One woman with a Vagifem pack every 8 weeks in 2020.
lmed <- data.table(
  lopnr = 1L,
  edatum = as.Date("2020-01-06") + 56L * (0:6),
  atc = "G03CA03",
  produkt = "Vagifem",
  fddd = 15,
  lnmn = "Vagifem, vaginaltablett 25 mikrogram Orifarm AB",
  antal = 1,
  lform = "Vaginaltablett"
)
hosp <- data.table(
  lopnr = integer(0),
  indatum = as.Date(character(0)),
  utdatum = as.Date(character(0))
)
# min_cell = 1 shows the counts of this toy example.
out <- pre2dup_comparison_v20261207(
  lmed,
  hosp,
  ids = 1L,
  pre2dup_categories = "A3",
  min_cell = 1
)
out$provenance[key %in% c("n_purchases_all", "n_unmatched_all")]
#>                key  value
#>             <char> <char>
#> 1: n_purchases_all      7
#> 2: n_unmatched_all   <NA>
# }
```
