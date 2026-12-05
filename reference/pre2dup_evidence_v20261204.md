# Evidence on LMED durations for MHT, without PRE2DUP, 2026-12-04

Takes MHT dispensings and hospital stays and returns five tables of
evidence about dispensed durations. Each table suppresses every cell
with fewer than \`min_cell\` persons or observations.

## Usage

``` r
pre2dup_evidence_v20261204(lmed, hosp, min_cell = 10)
```

## Arguments

- lmed:

  A data frame of dispensings with the columns \`lopnr\`, \`edatum\`,
  \`atc\`, \`produkt\`, \`fddd\`, \`lnmn\`, \`antal\`, \`forpddd\`,
  \`lform\` and \`startfp\`. \`edatum\` is a \`Date\` or an \`IDate\`.
  The function does not change \`lmed\`.

- hosp:

  A data frame of inpatient stays with the columns \`lopnr\`,
  \`indatum\` and \`utdatum\`, each date a \`Date\` or an \`IDate\`.

- min_cell:

  The smallest count of persons or observations that a released
  statistic needs. One positive number.

## Value

A named list of five \`data.table\`s: \`days_per_ddd\`, \`false_stops\`,
\`packages\`, \`groups\` and \`provenance\`.

## Details

The function drops returns first. A return is a row with \`antal \< 0\`
or \`fddd \< 0\`. It then keeps an MHT dispensing, a row whose \`atc\`
starts \`G03\` or equals \`G02BA03\`. It classifies \`produkt\` with the
2026-11-05 product table, and drops a product that the table classifies
\`notmht\`. A row with \`fddd\` missing or 0 stays, and it enters no
per-DDD statistic.

The function uses these definitions:

- A product family is \`produkt\` in lower case with every non-letter
  removed. \`Vagifem\` and \`Vagifem\` with a registered-trademark sign
  are the one family \`vagifem\`.

- A refill pair is two dispensings of the same person, family and
  \`lform\`. They are consecutive in date among the dispensings of that
  person, family and form, 7 to 365 days apart, and both have \`fddd \>
  0\`. A same-day pair is 0 days apart, so it is no pair.

- The observed days per DDD of a refill pair is the days between the two
  dates divided by the dispensed \`fddd\` of the first. The table gives
  the median over pairs.

- The days per DDD without PRE2DUP of a dispensing is the
  \`duration_days\` of \`lmed_durations_v20261105()\` divided by the
  dispensed \`fddd\`. The table gives the median over dispensings with
  \`fddd \> 0\`. Every such dispensing gets its own duration. The
  function passes a unique row number in place of \`lopnr\` and joins
  the output back on that number. This is exact because
  \`lmed_durations_v20261105()\` computes each row from that row alone:
  no rule reads another row of the person.

- An episode is the union of the intervals of
  \`lmed_durations_v20261105()\` per person and product category. A gap
  of 28 days or less is bridged.

- A stop is the end of an episode on or before 2024-10-02. An episode
  that ends later is censored.

- A false stop is a stop with a new dispensing of the same product
  category within 90 days after the episode end. Also, no hospital stay
  overlaps the gap. The gap runs from the day after the episode end to
  the day before that dispensing. A stay overlaps the gap when \`indatum
  \<= gap end\` and \`utdatum \>= gap start\`. A stay with no
  \`utdatum\` lasts to the gap end, and a stay with no \`indatum\`
  overlaps nothing. An empty gap, where the new dispensing is on the day
  after the episode end, overlaps no stay. The new dispensing is any
  dispensing of the input of that category, also one that
  \`lmed_durations_v20261105()\` drops.

- A dispensing matches its pack DDD when \`abs(fddd / antal - forpddd)
  \< 0.005\`. A dispensing with a missing \`fddd\`, \`antal\` or
  \`forpddd\` does not match.

- A dispensing is a starter pack when \`startfp\` is \`1\` or \`"J"\`. A
  missing \`startfp\` is no starter pack.

Each table has one row per key, and a row with too few cells has
\`suppressed = TRUE\`. A suppressed row keeps its keys and carries
\`NA\` in every count and statistic.

- \`days_per_ddd\` has one row per \`product_category\`, \`atc\`,
  \`form\` and \`family\`. It omits categories \`D3\` and \`E1\`. A row
  needs \`persons\` and \`refill_pairs\` of at least \`min_cell\`. Its
  \`days_per_ddd_without_pre2dup\` also needs \`min_cell\` dispensings
  and \`min_cell\` persons with such a dispensing, or it is \`NA\`. A
  row takes the \`atc\` of the first dispensing of each pair.

- \`false_stops\` has one row per \`product_category\`. A row needs
  \`persons\` and \`stops\` of at least \`min_cell\`. \`persons\` counts
  the persons with a stop.

- \`packages\` has one row per \`atc\`, \`produkt\`, \`lnmn\`, \`form\`
  and \`pack_ddd\`, which is \`forpddd\`. A row needs \`persons\` and
  \`dispensings\` of at least \`min_cell\`. A package refill pair is a
  refill pair with the same \`atc\`, \`lnmn\` and \`forpddd\`, and
  \`antal \> 0\` on the first dispensing. It belongs to the package of
  the first dispensing. \`refill_days_p10\`, \`refill_days_p50\` and
  \`refill_days_p90\` are type 7 quantiles of the days between the two
  dates divided by the \`antal\` of the first. They need \`min_cell\`
  package refill pairs and \`min_cell\` persons with such a pair, or
  they are \`NA\` and \`refill_suppressed = TRUE\`.

- \`groups\` has one row per \`product_category\`, \`atc\` and \`form\`
  of \`days_per_ddd\`. It lists only the unsuppressed families of the
  group, and its \`persons\` and \`refill_pairs\` count only those
  families. A group with two or more such families is \`inconsistent\`
  when the largest median observed days per DDD is more than 1.5 times
  the smallest. The flag is a screen and does not prove that a group is
  homogeneous. A group with no unsuppressed family is suppressed.

- \`provenance\` has one row per count of the run. No value holds a file
  path.

No table releases a count below \`min_cell\`, also in a row that is not
suppressed. Every count below \`min_cell\` is \`NA\`, and so is every
statistic computed from it. The count columns are \`persons\`,
\`refill_pairs\`, \`dispensings\`, \`dispensings_without_pre2dup\`,
\`stops\` and \`false_stops\`. With \`min_cell\` 10, a category with 3
false stops of 20 stops shows \`stops\` 20, and \`false_stops\` and
\`false_stop_rate\` as \`NA\`. A count of 0 is below \`min_cell\`, so it
is \`NA\` too. A package with a masked \`refill_pairs\` has
\`refill_suppressed = TRUE\`.

The function suppresses the warning of \`lmed_durations_v20261105()\`
about dropped rows. \`provenance\` counts those rows as
\`n_dropped_no_duration\`.

## Examples

``` r
if (FALSE) { # \dontrun{
evidence <- pre2dup_evidence_v20261204(lmed, hosp, min_cell = 10)
evidence$days_per_ddd
} # }
```
