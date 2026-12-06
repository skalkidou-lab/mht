# Compare MHT category weeks and approaches without and with PRE2DUP

Builds a weekly grid for \`ids\` and runs \`add_lmed_v20261206()\` on
it. It returns four tables that compare the weeks without PRE2DUP to the
weeks with PRE2DUP, with every count below \`min_cell\` masked.

## Usage

``` r
pre2dup_comparison_v20261206(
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

The grid holds one row per person in \`ids\` and per ISO week from
2006-W01 to 2024-W52, 991 weeks per person. It includes the week 53 of
2009, 2015 and 2020. The function calls \`add_lmed_v20261206()\` on the
grid with \`id_name = "lopnr"\` and \`create_rd = FALSE\`. The tables
use \`approach1\` to \`approach6\` and \`approachpre2dup1\` to
\`approachpre2dup6\` only.

The category weeks are the 33 category columns as built, before the
approach step. The function builds them again with the helpers of
\`add_lmed_v20261206()\`, in the same order and on the same input. The
set without PRE2DUP takes every category from the duration code. The set
with PRE2DUP takes each category in \`pre2dup_categories\` from
\`swereg::add_rxpre2dup()\`. The second build muffles its warnings,
because \`add_lmed_v20261206()\` gave the same warnings on the same
input.

The function uses these definitions, for each person, category and set:

- An episode is a run of consecutive \`TRUE\` weeks.

- A stop is an episode end in 2024-W39 or before, followed by 5 or more
  \`FALSE\` weeks. 13 weeks follow 2024-W39 in the grid. An episode end
  after 2024-W39 is no stop. This includes an episode end that fewer
  than 5 weeks follow, which is censored.

- A false stop is a stop where the category is \`TRUE\` again in week 6
  to week 13 after the episode end. Also, no hospital stay overlaps the
  \`FALSE\` span. The span runs from the Monday of the first \`FALSE\`
  week to the Sunday of the last \`FALSE\` week before the return. A
  stay overlaps the span when \`indatum \<= span end\` and \`utdatum \>=
  span start\`, or when \`indatum \<= span end\` and \`utdatum\` is
  missing. A stay with no \`indatum\` overlaps nothing. The function
  uses this rule only for false stops. \`swereg::add_rxpre2dup()\` uses
  the stays in \`hosp\` by its own rules.

The function returns these tables:

- \`category\` has one row for each of the 33 categories. \`pre2dup\` is
  \`TRUE\` for a category in \`pre2dup_categories\`. For each set, with
  the suffix \`\_without\` or \`\_with\`, it gives \`persons\`,
  \`person_weeks\`, \`episodes\`, \`stops\`, \`false_stops\` and
  \`false_stop_rate\`, which is \`false_stops / stops\`. \`persons\`
  counts the persons with one or more \`TRUE\` weeks of the category in
  that set.

- \`approach\` has one row per approach, 1 to 6, and per level that
  occurs in one set or both. For each set it gives \`persons\`, the
  persons with one or more weeks at that level, and \`person_weeks\`.

- \`agreement\` has one row per approach and per pair of
  \`level_without\` and \`level_with\` that occurs in the same
  person-week. It gives \`persons\` and \`person_weeks\`. Pairs that do
  not occur have no row. The reference level and the clash levels are
  levels like any other.

- \`provenance\` has one row per key, with a character \`value\`. It
  gives the version, the arguments, the grid, the counts in, and for
  each PRE2DUP group \`n_purchases:\<group\>\` and
  \`coverage:\<group\>\`. These come from the attribute
  \`pre2dup_coverage\` of \`add_lmed_v20261206()\`.

Before it masks any cell, the function checks the agreement table. For
each approach, the sum of \`person_weeks\` MUST equal the rows of the
grid. The sum per \`level_without\` MUST equal \`person_weeks_without\`
of that level, and the sum per \`level_with\` MUST equal
\`person_weeks_with\`. The function stops when one of them does not
hold.

The function masks small cells by these rules:

- In \`category\` and \`approach\`, a set is suppressed in a row when
  its \`persons\` is below \`min_cell\`. \`suppressed_without\` and
  \`suppressed_with\` show this. A suppressed set carries \`NA\` in
  every count and statistic of that set. The row keeps its keys.

- In \`agreement\`, a row with \`persons\` below \`min_cell\` has
  \`suppressed = TRUE\` and carries \`NA\` in \`persons\` and
  \`person_weeks\`.

- Every count below \`min_cell\` is \`NA\`, also in a row that is not
  suppressed. A count of 0 is below \`min_cell\`. \`false_stop_rate\` is
  \`NA\` when \`stops\` or \`false_stops\` of its set is \`NA\`.

- In \`provenance\`, every count below \`min_cell\` is \`NA\`, and so is
  the \`coverage\` of a group whose \`n_purchases\` is \`NA\`.

## See also

[`add_lmed_v20261206`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261206.md),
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
out <- pre2dup_comparison_v20261206(
  lmed,
  hosp,
  ids = 1L,
  pre2dup_categories = "A3",
  min_cell = 1
)
out$category[category == "A3"]
#>    category pre2dup persons_without persons_with person_weeks_without
#>      <char>  <lgcl>           <int>        <int>                <int>
#> 1:       A3    TRUE               1            1                   21
#>    person_weeks_with episodes_without episodes_with stops_without stops_with
#>                <int>            <int>         <int>         <int>      <int>
#> 1:                58                7             1             7          1
#>    false_stops_without false_stops_with false_stop_rate_without
#>                  <int>            <int>                   <num>
#> 1:                   6               NA               0.8571429
#>    false_stop_rate_with suppressed_without suppressed_with
#>                   <num>             <lgcl>          <lgcl>
#> 1:                   NA              FALSE           FALSE
out$agreement[approach == 6L]
#>    approach            level_without               level_with persons
#>       <int>                   <char>                   <char>   <int>
#> 1:        6                local_mht                local_mht       1
#> 2:        6 no_local_or_systemic_mht                local_mht       1
#> 3:        6 no_local_or_systemic_mht no_local_or_systemic_mht       1
#>    person_weeks suppressed
#>           <int>     <lgcl>
#> 1:           21      FALSE
#> 2:           37      FALSE
#> 3:          933      FALSE
# }
```
