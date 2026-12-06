# Evidence on LMED durations for MHT, without PRE2DUP

This article reports what
[`pre2dup_evidence_v20261204()`](https://skalkidou-lab.github.io/mht/reference/pre2dup_evidence_v20261204.md)
measured on LMED dispensings of menopausal hormone therapy (MHT). It
compares the durations that mht gives without PRE2DUP with the intervals
between refills. It also gives a proposed design workbook for the
durations with PRE2DUP. Every number in the text and the tables comes
from the files below when this article builds.

``` r
dir <- system.file("2023-mht", "pre2dup_evidence_20261204", package = "mht")
read_csv <- function(f) {
  return(fread(file.path(dir, f), encoding = "UTF-8", na.strings = ""))
}
days_per_ddd <- read_csv("days_per_ddd.csv")
false_stops <- read_csv("false_stops.csv")
packages <- read_csv("packages.csv")
groups <- read_csv("groups.csv")
provenance <- read_csv("provenance.csv")
design <- as.data.table(readxl::read_excel(
  file.path(dir, "rxpre2dup_design_proposed.xlsx"),
  sheet = "packages"
))
left_out <- as.data.table(readxl::read_excel(
  file.path(dir, "rxpre2dup_design_proposed.xlsx"),
  sheet = "left_out"
))
```

## Durations without PRE2DUP

Without PRE2DUP, mht gives each dispensing one day per dispensed DDD,
rounded to whole days. The duration of a dispensing is its `fddd`, the
DDD that LMED records for it. `lmed_durations_v20261105()` applies two
codebook rules to this value:

- A dispensing in category D3 or E1, the IUDs, gets a fixed duration of
  1680 days, or the product’s own fixed duration in the codebook. These
  dispensings carry no dispensed quantity, so they have no days per DDD.
- A progestogen with a minimum monthly dose in the codebook gets whole
  months of 28 days. A supply below its minimum number of months gets no
  duration.

A dispensing on day `edatum` with a duration of `d` days covers `edatum`
to `edatum + d - 1`.

With PRE2DUP, the duration of a dispensing comes from a design row of
its package. A design row gives three durations: `dur_min`, `dur_usual`
and `dur_max`.
[`swereg::add_rxpre2dup()`](https://papadopoulos-lab.github.io/swereg/reference/add_rxpre2dup.html)
matches a dispensing to a design row with an equal `atc`, `produkt` and
`lnmn`. The match also needs `fddd / antal` within 0.005 of the pack
DDD. This article proposes the design rows. It reports no PRE2DUP
periods.

## The measurement

The tables come from the dispensings of a fixed random sample of 500
batches of the register extract. `provenance.csv` lists the batch
numbers. The sample holds 322,451 women with an MHT dispensing, and
4,905,551 MHT dispensings from 2006-01-01 to 2024-12-31. It is not every
woman in the batches.

| Count                                                |         N |
|:-----------------------------------------------------|----------:|
| MHT dispensings read                                 | 4,905,551 |
| women with an MHT dispensing                         |   322,451 |
| returns dropped                                      |     6,159 |
| dispensings dropped with an ATC code that is not MHT |         0 |
| dispensings dropped with a product that is not MHT   |    20,189 |
| dispensings used                                     | 4,879,203 |
| dispensings without a duration without PRE2DUP       |    24,150 |
| hospital stays read                                  |   612,068 |

An MHT dispensing is an LMED row whose `atc` starts `G03` or equals
`G02BA03`. A return has `antal < 0` or `fddd < 0`, and the function
drops it first. The function also drops a product that the 2026-11-05
product table classifies as not MHT.

The function uses these definitions:

- A **product family** is `produkt` in lower case with every non-letter
  removed. `Vagifem®` and `Vagifem` are the one family `vagifem`.
- A **refill pair** is two dispensings of the same woman, product family
  and form. They are consecutive in date among her dispensings of that
  family and form. They are 7 to 365 days apart, and both have
  `fddd > 0`.
- The **observed days per DDD** of a refill pair is the days between the
  two dates divided by the `fddd` of the first dispensing. A table gives
  the median over refill pairs.
- The **days per DDD without PRE2DUP** of a dispensing is its duration
  from `lmed_durations_v20261105()` divided by its `fddd`. A table gives
  the median over dispensings with `fddd > 0`. The duration code runs on
  each dispensing on its own. A unique row number matches each
  dispensing back to its duration, so no dispensing is skipped. The code
  gives no duration to 24,150 dispensings, counted as
  `n_dropped_no_duration`.
- An **episode** is the union of the intervals without PRE2DUP per woman
  and product category. A gap of 28 days or less is bridged.
- A **stop** is an episode end followed by a gap of more than 28 days. A
  stop needs 90 days of follow-up before the end of observation,
  2025-01-01. So its episode end is on or before 2024-10-02, and a later
  episode end is censored.
- A **false stop** is a stop with a new dispensing of the same product
  category within 90 days after the episode end. No hospital stay
  overlaps the gap. The gap runs from the day after the episode end to
  the day before the new dispensing.
- A hospital stay **overlaps the gap** when it starts on or before the
  last gap day and ends on or after the first gap day. Both ends are
  inclusive. A stay with no discharge date counts as ongoing to the end
  of the gap. A gap of zero days, with the new dispensing on the day
  after the episode end, overlaps no stay.

A refill interval measures when a woman returned to the pharmacy. It
does not measure what she used. A woman who keeps a stock returns later
than her use needs, and a woman who refills early returns sooner. A
median over many refill pairs is a summary of return times only.

## Observed days per DDD and days per DDD without PRE2DUP

| Category | ATC | Form | Family | Women | Refill pairs | Observed days per DDD | Days per DDD without PRE2DUP | Ratio |
|:---|:---|:---|:---|---:|---:|---:|---:|---:|
| A1 | G03CA03 | Depotplåster | climara | 148 | 1,048 | 1.01 | 1.00 | 1.01 |
| A1 | G03CA03 | Depotplåster | estradot | 17,510 | 193,328 | 1.13 | 1.00 | 1.13 |
| A1 | G03CA03 | Depotplåster | evopad | 184 | 574 | 2.30 | 1.01 | 2.27 |
| A1 | G03CA03 | Depotplåster | evorel | 1,786 | 17,629 | 1.14 | 1.00 | 1.14 |
| A1 | G03CA03 | Depotplåster | oesclim | 75 | 239 | 1.76 | 1.00 | 1.76 |
| A1 | G03CA03 | Gel | divigel | 4,675 | 39,435 | 1.20 | 1.00 | 1.20 |
| A1 | G03CA03 | Transdermal gel | estrogel | 2,633 | 9,746 | 1.40 | 1.00 | 1.40 |
| A1 | G03CA03 | Transdermal spray, lösning | lenzetto | 8,899 | 41,642 | 0.61 | 1.00 | 0.61 |
| A2 | G03CA03 | Dragerad tablett | progynon | 11,636 | 137,475 | 1.57 | 1.00 | 1.57 |
| A2 | G03CA03 | Tablett | femanest | 8,481 | 105,411 | 1.76 | 1.00 | 1.76 |
| A3 | G03CA03 | Vaginalinlägg | oestring | 15,198 | 183,375 | 1.01 | 1.00 | 1.01 |
| A3 | G03CA03 | Vaginaltablett | vagidonna | 6,337 | 21,402 | 8.96 | 1.04 | 8.60 |
| A3 | G03CA03 | Vaginaltablett | vagifem | 64,437 | 845,474 | 8.33 | 1.04 | 8.00 |
| A3 | G03CA03 | Vaginaltablett | vagirux | 1,123 | 2,951 | 9.27 | 1.04 | 8.90 |
| A4 | G03CA04 | Vaginalgel | blissel | 4,531 | 25,806 | 11.60 | 1.07 | 10.87 |
| A4 | G03CA04 | Vaginalkräm | ovesterin | 20,763 | 106,846 | 0.89 | 1.00 | 0.89 |
| A4 | G03CA04 | Vagitorium | estrokad | 254 | 812 | 23.67 | 0.89 | 26.63 |
| A4 | G03CA04 | Vagitorium | ovesterin | 19,125 | 90,500 | 1.33 | 1.00 | 1.33 |
| A4 | G03XX01 | Vagitorium | intrarosa | 1,726 | 8,616 | 1.86 | 1.00 | 1.86 |
| A5 | G03CA04 | Tablett | oestriolaspen | 1,034 | 24,668 | 1.99 | 1.00 | 1.99 |
| A5 | G03CA04 | Tablett | oestriolimipharma | 267 | 1,005 | 1.04 | 1.00 | 1.04 |
| A5 | G03CA04 | Tablett | oestriolmylan | 561 | 3,084 | 1.84 | 1.00 | 1.84 |
| B1 | G03FA01 | Depotplåster | estalis | 3,990 | 21,794 | 1.14 | 1.00 | 1.14 |
| B1 | G03FB05 | Depotplåster | estalissekvens | 300 | 1,578 | 1.04 | 1.00 | 1.03 |
| B2 | G03FA01 | Filmdragerad tablett | activelle | 10,215 | 83,207 | 1.06 | 1.00 | 1.06 |
| B2 | G03FA01 | Filmdragerad tablett | eviana | 1,145 | 11,016 | 1.04 | 1.00 | 1.04 |
| B2 | G03FA01 | Filmdragerad tablett | kliogest | 448 | 4,298 | 1.00 | 1.00 | 1.00 |
| B2 | G03FA01 | Filmdragerad tablett | noresmea | 4,238 | 14,481 | 1.43 | 1.00 | 1.43 |
| B2 | G03FA01 | Tablett | cliovelle | 9,160 | 62,906 | 1.11 | 1.00 | 1.11 |
| B2 | G03FA01 | Tablett | femanor | 2,849 | 27,118 | 1.02 | 1.00 | 1.02 |
| B3 | G03FA12 | Tablett | duova | 69 | 97 | 1.17 | 1.00 | 1.17 |
| B3 | G03FA12 | Tablett | indivina | 11,857 | 145,165 | 1.04 | 1.00 | 1.04 |
| B3 | G03FA12 | Tablett | premelle | 31 | 34 | 0.88 | 1.00 | 0.88 |
| B4 | G03FA14 | Filmdragerad tablett | femostonconti | 1,913 | 10,952 | 1.01 | 1.00 | 1.01 |
| B6 | G03FA17 | Filmdragerad tablett | angemin | 499 | 5,461 | 1.06 | 1.00 | 1.06 |
| B7 | G03FB05 | Depotplåster | sequidot | 827 | 4,900 | 1.00 | 1.00 | 1.00 |
| B8 | G03FB05 | Filmdragerad tablett | novofem | 11,075 | 93,064 | 1.01 | 1.00 | 1.01 |
| B8 | G03FB05 | Filmdragerad tablett | trisekvens | 1,325 | 9,495 | 1.01 | 1.00 | 1.01 |
| B8 | G03FB05 | Tablett | femasekvens | 3,031 | 21,433 | 1.01 | 1.00 | 1.01 |
| B9 | G03FB06 | Tablett | divinaplus | 1,330 | 10,158 | 1.02 | 1.00 | 1.02 |
| B9 | G03FB06 | Tablett | trivina | 927 | 8,346 | 1.01 | 1.00 | 1.01 |
| B11 | G03FB08 | Filmdragerad tablett | femoston | 1,130 | 5,889 | 1.00 | 1.00 | 1.00 |
| B12 | G03FB09 | Tablett | cyclabil | 69 | 111 | 1.00 | 1.00 | 1.00 |
| C1 | G03DA04 | INJEKTIONSVÄTSKA | progesteron | 23 | 42 | 0.09 | 1.00 | 0.09 |
| C1 | G03DA04 | KAPSLAR | utrogest | 11 | 67 | 2.93 | 0.93 | 3.14 |
| C1 | G03DA04 | Vaginalgel | crinone | 2,256 | 6,666 | 2.47 | 1.87 | 1.32 |
| C1 | G03DA04 | Vaginalkapsel, mjuk | utrogestan | 3,388 | 21,759 | 0.68 | 2.24 | 0.30 |
| C1 | G03DA04 | Vaginaltablett | lutinus | 3,264 | 11,384 | 0.99 | 3.20 | 0.31 |
| C1 | G03DA04 | Vagitorium | cyclogest | 188 | 566 | 0.19 | 8.40 | 0.02 |
| C1 | G03DA04 | Vagitorium | progesteronmicapl | 4,583 | 13,265 | 0.29 | 8.37 | 0.03 |
| C2 | G03DA04 | Injektionsvätska, lösning | prolutex | 51 | 177 | 0.20 | 1.00 | 0.20 |
| C3 | G03AC09 | Filmdragerad tablett | azalia | 4,295 | 11,882 | 1.06 | 7.00 | 0.15 |
| C3 | G03AC09 | Filmdragerad tablett | ceranor | 268 | 299 | 1.30 | 1.00 | 1.30 |
| C3 | G03AC09 | Filmdragerad tablett | cerazette | 42,443 | 407,619 | 1.01 | 7.00 | 0.14 |
| C3 | G03AC09 | Filmdragerad tablett | desogestrelorifarm | 958 | 1,876 | 1.09 | 7.00 | 0.16 |
| C3 | G03AC09 | Filmdragerad tablett | desogestrelsandoz | 3,594 | 8,766 | 1.10 | 7.00 | 0.16 |
| C3 | G03AC09 | Filmdragerad tablett | desogestrelteva | 192 | 237 | 1.01 | 7.00 | 0.14 |
| C3 | G03AC09 | Filmdragerad tablett | gestrina | 3,680 | 11,974 | 1.02 | 7.00 | 0.15 |
| C3 | G03AC09 | Filmdragerad tablett | velavel | 3,351 | 7,553 | 1.23 | 7.00 | 0.18 |
| C3 | G03AC09 | Filmdragerad tablett | zarelle | 892 | 1,772 | 1.00 | 7.00 | 0.14 |
| C3 | G03AC09 | Tablett | desogestrelstada | 1,380 | 2,430 | 1.10 | 7.00 | 0.16 |
| C3 | G03AC09 | Tablett | vinelle | 8,591 | 35,801 | 1.10 | 7.00 | 0.16 |
| C3 | G03AC10 | Filmdragerad tablett | slinda | 1,380 | 7,875 | 0.94 | 1.00 | 0.94 |
| C3 | G03DB08 | Tablett | dienogestbesins | 13 | 66 | 0.94 | 1.00 | 0.94 |
| C3 | G03DB08 | Tablett | endovelle | 66 | 425 | 1.00 | 1.00 | 1.00 |
| C3 | G03DB08 | Tablett | visanne | 198 | 2,232 | 1.01 | 1.00 | 1.01 |
| C4 | G03DA02 | Tablett | gestapuran | 1,529 | 3,826 | 1.88 | 7.00 | 0.27 |
| C4 | G03DA02 | Tablett | provera | 18,450 | 79,014 | 0.96 | 7.00 | 0.14 |
| C4 | G03DC02 | Tablett | primolutnor | 14,967 | 50,298 | 2.05 | 5.60 | 0.37 |
| C4 | G03DC03 | Tablett | orgametril | 287 | 4,713 | 1.00 | 6.00 | 0.17 |
| C5 | G03DB01 | Filmdragerad tablett | duphaston | 34 | 90 | 1.17 | 2.33 | 0.50 |
| D1 | G03AC06 | Injektionsvätska, suspension | depoprogevera | 244 | 790 | 1.04 | 1.00 | 1.03 |
| D1 | G03AC06 | Injektionsvätska, suspension | depoprovera | 2,867 | 20,788 | 0.99 | 1.00 | 0.99 |
| D1 | G03AC06 | Injektionsvätska, suspension, förfylld spruta | depoprovera | 13,398 | 213,593 | 1.00 | 1.00 | 1.00 |
| D2 | G03AC08 | Implantat | implanon | 23 | 24 | 0.15 | 1.00 | 0.15 |
| D2 | G03AC08 | Implantat | nexplanon | 38 | 49 | 0.12 | 1.00 | 0.12 |
| F1 | G03CX01 | Tablett | boltin | 588 | 1,059 | 1.08 | 1.00 | 1.08 |
| F1 | G03CX01 | Tablett | livial | 4,714 | 49,509 | 1.05 | 1.00 | 1.05 |
| F1 | G03CX01 | Tablett | tibelia | 611 | 1,107 | 1.83 | 1.00 | 1.83 |
| F1 | G03CX01 | Tablett | tibocina | 1,974 | 8,028 | 1.43 | 1.00 | 1.43 |
| F1 | G03CX01 | Tablett | tibolonaristo | 1,532 | 7,810 | 1.31 | 1.00 | 1.31 |
| F1 | G03CX01 | Tablett | tibolonmylan | 710 | 1,230 | 1.93 | 1.00 | 1.93 |
| F1 | G03CX01 | Tablett | tibolonorifarm | 2,120 | 11,828 | 1.14 | 1.00 | 1.14 |
| H1 | G03BA03 | Depotplåster | intrinsa | 91 | 330 | 36.25 | 1.25 | 29.00 |
| H1 | G03BA03 | Gel i dospåse | testogel | 43 | 56 | 1.26 | 1.00 | 1.26 |
| H1 | G03BA03 | Injektionsvätska, lösning | nebido | 2,027 | 44,854 | 1.28 | 1.01 | 1.27 |
| H1 | G03BA03 | Kapsel, mjuk | undestortestocaps | 95 | 742 | 2.15 | 1.00 | 2.15 |
| H1 | G03BA03 | Transdermal gel | testavan | 452 | 3,598 | 1.02 | 0.99 | 1.03 |
| H1 | G03BA03 | Transdermal gel | testim | 108 | 646 | 1.07 | 1.00 | 1.07 |
| H1 | G03BA03 | Transdermal gel | testogel | 2,333 | 23,628 | 1.07 | 1.00 | 1.07 |
| H1 | G03BA03 | Transdermal gel | tostrex | 2,414 | 27,974 | 1.27 | 1.00 | 1.27 |
| I1 | G03AC01 | Tablett | minipe | 8,604 | 81,816 | 1.01 | 1.00 | 1.01 |
| I2 | G03AC02 | Tablett | exlutena | 8,033 | 89,064 | 1.01 | 1.00 | 1.01 |

The table shows the 93 released product families of 121. The other 28
are suppressed. The ratio is the observed days per DDD divided by the
days per DDD without PRE2DUP. A ratio near 1 means that women returned
when the DDD of the dispensing ran out. The largest ratio is 29.00, for
intrinsa (Depotplåster, category H1). There the observed median is 36.25
days per DDD against 1.25 without PRE2DUP.

## False stops without PRE2DUP

| Category | Women with a stop |     Stops | False stops | False stop rate |
|:---------|------------------:|----------:|------------:|----------------:|
| A1       |            30,104 |   123,844 |      68,734 |           0.555 |
| A2       |            22,531 |   148,442 |      96,718 |           0.652 |
| A3       |           101,745 | 1,002,581 |     509,813 |           0.509 |
| A4       |            67,516 |   187,441 |      55,413 |           0.296 |
| A5       |             2,291 |     9,305 |       5,265 |           0.566 |
| B1       |             7,000 |    17,124 |       4,647 |           0.271 |
| B2       |            22,842 |    72,923 |      32,565 |           0.447 |
| B3       |            15,297 |    50,291 |      21,391 |           0.425 |
| B4       |             2,189 |     3,296 |       1,163 |           0.353 |
| B6       |               733 |     2,242 |         884 |           0.394 |
| B7       |             1,392 |     2,636 |         712 |           0.270 |
| B8       |            18,988 |    37,698 |      12,952 |           0.344 |
| B9       |             3,042 |     6,063 |       2,010 |           0.332 |
| B11      |             1,392 |     1,943 |         553 |           0.285 |
| B12      |                93 |       100 |        \<10 |            \<10 |
| C1       |            14,048 |    19,548 |       2,445 |           0.125 |
| C2       |                55 |        64 |        \<10 |            \<10 |
| C3       |            61,377 |    72,053 |       1,346 |           0.019 |
| C4       |            78,006 |   122,520 |       5,855 |           0.048 |
| C5       |               107 |       137 |          12 |           0.088 |
| D1       |            16,543 |    65,428 |      33,948 |           0.519 |
| D2       |             7,438 |    12,001 |       1,165 |           0.097 |
| D3       |               225 |       225 |        \<10 |            \<10 |
| E1       |            78,704 |   110,074 |       2,824 |           0.026 |
| F1       |             8,853 |    30,296 |      13,890 |           0.458 |
| H1       |             6,948 |    41,489 |      22,805 |           0.550 |
| I1       |            12,243 |    22,646 |       6,337 |           0.280 |
| I2       |            11,259 |    21,103 |       6,487 |           0.307 |

The table shows the 28 released product categories of 29. The false stop
rate is the false stops divided by the stops. It is highest in category
A2, at 0.652, and lowest in category C3, at 0.019. A false stop is an
episode end without PRE2DUP that a later dispensing of the woman
contradicts.

## Proposed groups

A proposed group is one product category, `atc` and form. It lists only
its released product families, and its counts include only those
families. A group with two or more families is inconsistent when the
largest median observed days per DDD is more than 1.5 times the
smallest. The flag is a screen. It does not prove that a group is
homogeneous.

Of 64 proposed groups, 12 are suppressed and 52 are released. Of the
released groups, 34 have one family and 18 have two or more. The 6
inconsistent groups are these:

| Category | ATC | Form | Families | Largest over smallest median |
|:---|:---|:---|:---|---:|
| A1 | G03CA03 | Depotplåster | climara, estradot, evopad, evorel, oesclim | 2.27 |
| A4 | G03CA04 | Vagitorium | estrokad, ovesterin | 17.75 |
| A5 | G03CA04 | Tablett | oestriolaspen, oestriolimipharma, oestriolmylan | 1.91 |
| C1 | G03DA04 | Vagitorium | cyclogest, progesteronmicapl | 1.54 |
| C4 | G03DA02 | Tablett | gestapuran, provera | 1.95 |
| F1 | G03CX01 | Tablett | boltin, livial, tibelia, tibocina, tibolonaristo, tibolonmylan, tibolonorifarm | 1.85 |

## Proposed design rows for PRE2DUP

`rxpre2dup_design_proposed.xlsx` holds sheet `packages` in the format of
[`swereg::rxpre2dup_read_design()`](https://papadopoulos-lab.github.io/swereg/reference/rxpre2dup_read_design.html),
and sheet `left_out`. It holds one design row per package of
`packages.csv` that is released and has released refill days. That is
215 of 312 packages. Sheet `packages` has 215 design rows and sheet
`left_out` has 0.

A package refill pair is a refill pair with the same `atc`, `lnmn` and
pack DDD. Its refill days are the days between its two dates divided by
the `antal` of the first dispensing. The durations of a design row come
from the 10th, 50th and 90th percentiles of its refill days:

- `dur_min` is `max(1, round(refill_days_p10))`.
- `dur_usual` is `max(dur_min, round(refill_days_p50))`.
- `dur_max` is `max(dur_usual, round(refill_days_p90))`.

Each design row has `status` auto. The table counts the design rows per
product category.

| Category | Design rows | Smallest dur_usual | Largest dur_usual |
|:---------|------------:|-------------------:|------------------:|
| A1       |          40 |                 23 |               121 |
| A2       |           6 |                 84 |               100 |
| A3       |          21 |                 46 |                91 |
| A4       |           7 |                 52 |               106 |
| A5       |           5 |                 90 |              1000 |
| B1       |           8 |                 31 |                95 |
| B2       |           8 |                 84 |               120 |
| B3       |           7 |                 60 |                98 |
| B4       |           2 |                 85 |                85 |
| B6       |           1 |                 89 |                89 |
| B7       |           2 |                 32 |                84 |
| B8       |           3 |                 85 |                85 |
| B9       |           2 |                 86 |                92 |
| B11      |           2 |                 84 |                85 |
| B12      |           1 |                 84 |                84 |
| C1       |          25 |                  4 |                79 |
| C2       |           1 |                 14 |                14 |
| C3       |          26 |                 29 |               179 |
| C4       |          15 |                 30 |               129 |
| C5       |           1 |                 70 |                70 |
| D1       |           3 |                 89 |                93 |
| D2       |           2 |                115 |               148 |
| F1       |          10 |                 79 |               162 |
| H1       |          15 |                 29 |                76 |
| I1       |           1 |                 85 |                85 |
| I2       |           1 |                 85 |                85 |

Read the workbook with
`system.file("2023-mht", "pre2dup_evidence_20261204", "rxpre2dup_design_proposed.xlsx", package = "mht")`.
`packages.csv` in the same folder gives the counts of each package. It
also gives the share of dispensings that match the pack DDD and the
share of starter packs.

## Suppression

Each table needs at least 10 women and 10 observations for a released
statistic. A table shows a masked or suppressed cell as “\<10”.

- A `days_per_ddd` row needs 10 women and 10 refill pairs. Its days per
  DDD without PRE2DUP also needs 10 dispensings and 10 women with such a
  dispensing.
- A `false_stops` row needs 10 women with a stop and 10 stops.
- A `packages` row needs 10 women and 10 dispensings. Its refill days
  also need 10 package refill pairs and 10 women with such a pair.
- A `groups` row is suppressed when all its families are suppressed.

A suppressed row keeps its keys and has no count and no statistic. In a
released row, every count below 10 is masked, and so is every statistic
computed from it. A group lists only released families, so a suppressed
count cannot be recovered by subtraction.

| Table        | Rows | Suppressed rows |
|:-------------|-----:|----------------:|
| days_per_ddd |  121 |              28 |
| false_stops  |   29 |               1 |
| packages     |  312 |              43 |
| groups       |   64 |              12 |
