# Evidence for the MHT exposure definition of add_lmed_v20261218()

This article gives the evidence for the methods text of
[`vignette("lmed-v20261218")`](https://skalkidou-lab.github.io/mht/articles/lmed-v20261218.md).
Each section follows one group of claims in that text. For each claim it
gives the input, the measured result and the
[`stopifnot()`](https://rdrr.io/r/base/stopifnot.html) assertion that
stops the build when the result changes.

Every run here calls
[`add_lmed_v20261218()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261218.md)
through the internal helper `mht:::lmed_toy_run_v20261218()`. The helper
builds a skeleton of one woman, with weeks numbered from 1 starting
Monday 2020-01-06. Unless a section says otherwise, the runs leave the
categories of the dispensed products out of `pre2dup_categories`. Their
periods then follow the duration rule, and the weeks of each example are
exact. The chunks read the PRE2DUP columns, `approachpre2dup<N>` and
`rd_approachpre2dup<N>_<variant>_<rule>`, unless a section names another
column.

The test file, `tests/testthat/test-lmed-v20261218-evidence.R`, holds
the other checks: agreement with older functions, malformed inputs and
error messages, the synthetic fixture, and the exhaustive rule checks.

## 1. Product lookup, categories and exclusion flags

**Claim.** Each dispensation is classified by its product name, using
the product table `product_table_20261105.xlsx`. Its `G` sheet holds the
ATC groups G02 and G03, and its `other` sheet holds every other ATC
code.

``` r
sheet_atc <- lapply(c(G = "G", other = "other"), function(s) readxl::read_excel(product_table, sheet = s, col_types = "text")$atc)
lengths(sheet_atc)
#>     G other 
#>   182  2425
stopifnot(
  all(sheet_atc$G %like% "^G0[23]"), !any(sheet_atc$other %like% "^G0[23]"),
  sum(lengths(sheet_atc)) == nrow(ptab)
)
```

**Claim.** The function reduces a product name to its ASCII letters in
lower case, and looks that key up on an exact match. Extra letters do
not match: `Estradot Matrix` has no row, and the function stops on it.
The test file checks that error message.

``` r
key_of(c("Estradot 25", "Estradot®", "Estradot", "Estradot Matrix"))
#> [1] "estradot"       "estradot"       "estradot"       "estradotmatrix"
spellings <- lapply(c("Estradot 25", "Estradot®", "Estradot"), function(p) toy(rx(p, 1, 10)))
stopifnot(
  all(key_of(c("Estradot 25", "Estradot®", "Estradot")) == "estradot"),
  "estradot" %chin% ptab$produkt_clean,
  !key_of("Estradot Matrix") %chin% ptab$produkt_clean,
  identical(which(spellings[[1]]$A1), 1:10),
  identical(spellings[[1]], spellings[[2]]),
  identical(spellings[[1]], spellings[[3]])
)
```

**Claim.** Each product is classified into one of the categories, or as
not MHT. The 33 categories are the 32 grid categories that hold a
product, plus Duavive (`G1`). Table 1 of
[`vignette("lmed-v20261218")`](https://skalkidou-lab.github.io/mht/articles/lmed-v20261218.md)
lists the products.

``` r
legend <- ptab[classification != "notmht",
  .(meaning = paste(unique(sub(" \\(.*\\)$", "", classification_meaning)), collapse = " | "),
    products = paste(unique(produkt_raw), collapse = ", ")),
  keyby = .(category = classification)
]
legend <- legend[match(cat_order(category), category)]
ptab[, .(rows = .N), keyby = .(mht = classification != "notmht", sheet = fifelse(atc %like% "^G0[23]", "G", "other"))]
#> Key: <mht, sheet>
#>       mht  sheet  rows
#>    <lgcl> <char> <int>
#> 1:  FALSE      G    29
#> 2:  FALSE  other  2425
#> 3:   TRUE      G   153
stopifnot(nrow(legend) == 33L, !anyNA(legend$products))
```

**Claim.** A product classified as not MHT contributes no exposure, and
no warning names it. Every row of the `other` sheet is `notmht`, and no
`other` row is flagged. The chunk runs one `notmht` product of the `G`
sheet for 30 weeks, with Divigel for 10 weeks.

``` r
# from chunk notmht
notmht_g <- ptab[classification == "notmht" & atc %like% "^G0[23]", unique(produkt_raw)]
other <- ptab[!atc %like% "^G0[23]"]
notmht_rx <- rbind(rx("Divigel", 1, 10), rx(notmht_g[1], 1, 30))
warned <- character(0)
with_notmht <- withCallingHandlers(
  mht:::lmed_toy_run_v20261218(notmht_rx, 40L, setdiff(rec, "A1")),
  warning = function(w) warned <<- c(warned, conditionMessage(w))
)
episodes(with_notmht, ap(1))
#>     from    to weeks             level
#>    <int> <int> <int>            <char>
#> 1:     1    10    10      systemic_mht
#> 2:    11    40    30 local_or_none_mht
stopifnot(
  length(notmht_g) > 0L, length(warned) == 0L,
  all(other$classification == "notmht"), all(other$exclude_entire_person == "FALSE"),
  identical(with_notmht[[ap(1)]], toy(rx("Divigel", 1, 10))[[ap(1)]])
)
```

**Claim.** The table flags some products with `exclude_entire_person`. A
flagged product keeps its category. Every `A7` product, the injected
oestrogens, is flagged.

``` r
ptab[exclude_entire_person == "TRUE", .(produkt_raw, classification, exclusion_reason)]
#>                              produkt_raw classification
#>                                   <char>         <char>
#> 1:                           Delestrogen             A7
#> 2:                    Estradiol Valerate             A7
#> 3:                             Neofollin             A7
#> 4:                             Cyclogest             C1
#> 5: Extempore ATC-kod G03DA04 Progesteron             C1
#> 6:    Lugesteron 100 mg -kapseli, pehmeä             C1
#> 7:    Lugesteron 200 mg -kapseli, pehmeä             C1
#> 8:                              Prolutex             C2
#> 9:       Prolutex 25 mg Injektionslösung             C2
#>                            exclusion_reason
#>                                      <char>
#> 1:        possible gender-affirming therapy
#> 2:        possible gender-affirming therapy
#> 3:        possible gender-affirming therapy
#> 4:   private prescribing without monitoring
#> 5:   private prescribing without monitoring
#> 6:   private prescribing without monitoring
#> 7:   private prescribing without monitoring
#> 8: possible gender-affirming therapy or IVF
#> 9: possible gender-affirming therapy or IVF
stopifnot(all(ptab[classification == "A7", exclude_entire_person] == "TRUE"))
```

**Claim.** `ri_mht_excluded_product` is `TRUE` in every week of a woman
whose supplied dispensations include a flagged product. The flag reads
the whole supplied history: a flagged dispensation with no date, or one
after follow-up, also flags every observed week. Where one woman holds
products flagged for different reasons, `ri_mht_excluded_reason` joins
the reasons in sorted order. The function removes nobody.

The first woman holds Neofollin and Prolutex. The second holds Neofollin
with no date and no quantity. The third holds Neofollin in week 100,
after her 40 observed weeks.

``` r
reason_of <- function(p) ptab[produkt_clean == key_of(p), unique(exclusion_reason)]
two <- toy(rbind(rx("Neofollin", 1, 4), rx("Prolutex", 1, 4)))
undated <- toy(rx("Neofollin", NA, 0, fddd = NA_real_))
late <- toy(rx("Neofollin", 100, 4))
unique(two$ri_mht_excluded_reason)
#> [1] "possible gender-affirming therapy; possible gender-affirming therapy or IVF"
sapply(list(first = two, second = undated, third = late), function(skel) {
  c(weeks = nrow(skel), flagged_weeks = sum(skel$ri_mht_excluded_product), A7_weeks = sum(skel$A7))
})
#>               first second third
#> weeks            40     40    40
#> flagged_weeks    40     40    40
#> A7_weeks          4      0     0
stopifnot(
  identical(unique(two$ri_mht_excluded_reason), paste(sort(c(reason_of("Neofollin"), reason_of("Prolutex"))), collapse = "; ")),
  all(two$ri_mht_excluded_product),
  all(undated$ri_mht_excluded_product), !any(undated$A7),
  all(late$ri_mht_excluded_product), !any(late$A7),
  nrow(late) == 40L
)
```

The study defines the window of ascertainment through the dispensations
it passes.

## 2. PRE2DUP routing, design coverage and licence dispensings

**Claim.** The recommended `pre2dup_categories` holds every grid
category except `D2`, `D3` and `E1`. Of the 32 grid categories with a
product, 29 take PRE2DUP. `D4` is a grid category with no product. `G1`
holds a product and has no grid column.

``` r
rec
#>  [1] "A1"  "A2"  "A3"  "A4"  "A5"  "A6"  "A7"  "B1"  "B2"  "B3"  "B4"  "B5" 
#> [13] "B6"  "B7"  "B8"  "B9"  "B10" "B11" "B12" "C1"  "C2"  "C3"  "C4"  "C5" 
#> [25] "D1"  "D4"  "F1"  "H1"  "I1"  "I2"
held <- setdiff(unique(ptab$classification), "notmht")
grid <- mht:::lmed_categories_v20261206
stopifnot(
  length(rec) == 30L,
  identical(setdiff(grid, rec), c("D2", "D3", "E1")),
  length(intersect(grid, held)) == 32L,
  length(intersect(rec, held)) == 29L,
  identical(setdiff(grid, held), "D4"),
  identical(setdiff(held, grid), "G1")
)
```

**Claim.**
[`add_lmed_v20261218()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261218.md)
writes the PRE2DUP columns: `approachpre2dup1` to `approachpre2dup6`,
and 28 `rd_approachpre2dup*` columns. The categories in
`pre2dup_categories` take their weeks from PRE2DUP. The woman has a
Vagifem pack every 8 weeks, with `A3` in `pre2dup_categories`. PRE2DUP
gives `local_mht` to weeks that the duration rule leaves untreated.

``` r
vagifem <- data.table(
  lopnr = 1L, edatum = monday + 56L * (0:6), atc = "G03CA03", produkt = "Vagifem", fddd = 15,
  lnmn = "Vagifem, vaginaltablett 25 mikrogram Orifarm AB", antal = 1, lform = "Vaginaltablett"
)
vag <- toy(vagifem, 60L, categories = "A3")
pd_cols <- grep("pre2dup", names(vag), value = TRUE)
pd_cols[!startsWith(pd_cols, "rd_")]
#> [1] "approachpre2dup1" "approachpre2dup2" "approachpre2dup3" "approachpre2dup4"
#> [5] "approachpre2dup5" "approachpre2dup6"
vag[, .N, keyby = .(approach6, approachpre2dup6)]
#> Key: <approach6, approachpre2dup6>
#>                   approach6         approachpre2dup6     N
#>                      <char>                   <char> <int>
#> 1:                local_mht                local_mht    21
#> 2: no_local_or_systemic_mht                local_mht    37
#> 3: no_local_or_systemic_mht no_local_or_systemic_mht     2
stopifnot(
  identical(pd_cols[!startsWith(pd_cols, "rd_")], paste0("approachpre2dup", 1:6)),
  sum(startsWith(pd_cols, "rd_approachpre2dup")) == 28L,
  vag[approach6 != "local_mht", any(approachpre2dup6 == "local_mht")]
)
```

**Claim.** PRE2DUP and the duration rule give different consequences for
the progestogens of the recommended set. Each woman takes Divigel for 60
weeks with one progestogen dispensation, under the recommended set. The
chunk compares `approach3`, the duration-rule column of the same run,
with `approachpre2dup3`.

- One vaginal Utrogestan 200 mg dispensation of 100 DDD (`C1`).
- One Provera dispensation of 8 DDD (`C4`). The whole-months rule of the
  duration rule drops it.

``` r
# from chunk pre2dup-methods-values
pd_rx <- function(produkt, atc, lnmn, lform, week, fddd, antal = 1) {
  return(data.table(lopnr = 1L, edatum = monday + 7L * (week - 1L), atc = atc, produkt = produkt,
                    fddd = fddd, lnmn = lnmn, antal = antal, lform = lform))
}
pd_long <- pd_rx("Divigel", "G03CA03", "Divigel, gel 1 mg", "Gel", 1L, 420)
utro <- pd_rx("Utrogestan", "G03DA04", "Utrogestan, vaginalkapsel, mjuk 200 mg Orifarm AB", "Vaginalkapsel, mjuk", 1L, 100)
provera <- pd_rx("Provera", "G03DA02", "Provera, tablett 10 mg", "Tablett", 1L, 8)
utro_mixed <- toy(rbind(utro, pd_long), 60L, rec)
provera_mixed <- toy(rbind(provera, pd_long), 60L, rec)
bio <- "estrogen_progesterone_bioidentical"
syn <- "estrogen_progesterone_synthetic"
data.table(
  progestogen = c("Utrogestan", "Provera"),
  approach3_weeks = c(sum(utro_mixed$approach3 == bio), sum(provera_mixed$approach3 == syn)),
  approachpre2dup3_weeks = c(sum(utro_mixed$approachpre2dup3 == bio), sum(provera_mixed$approachpre2dup3 == syn))
)
#>    progestogen approach3_weeks approachpre2dup3_weeks
#>         <char>           <int>                  <int>
#> 1:  Utrogestan              32                      9
#> 2:     Provera               0                      5
attr(utro_mixed, "pre2dup_coverage")
#>                             group product_category     atc n_purchases coverage
#>                            <char>           <char>  <char>       <int>    <num>
#> 1:                 A1|G03CA03|Gel               A1 G03CA03           1        0
#> 2: C1|G03DA04|Vaginalkapsel, mjuk               C1 G03DA04           1        1
stopifnot(
  identical(which(utro_mixed$approach3 == bio), 1:32),
  identical(which(utro_mixed$approachpre2dup3 == bio), 1:9),
  !any(provera_mixed$approach3 == syn),
  identical(which(provera_mixed$approachpre2dup3 == syn), 1:5)
)
```

**Claim.** PRE2DUP takes package parameters from the approved design
file `rxpre2dup_design_20261218.xlsx`. A package with no row in it takes
the general PRE2DUP parameters for ATC `G03`. mht passes no global
parameter, so `days_covered` and `global_hosp_max` keep the defaults of
`swereg`.

The attribute `pre2dup_coverage`, printed above, gives the share of
dispensations in each PRE2DUP group that match a design row. The
Utrogestan pack has a design row, and Divigel 1 mg gel has none.

``` r
# from chunk pre2dup-methods-values
coverage <- attr(utro_mixed, "pre2dup_coverage")
pd_formals <- formals(swereg:::.pre2dup_periods)
family_groups <- fread(system.file("2023-mht", "pre2dup_groups_20261206.csv", package = "mht"))
c(days_covered = pd_formals$days_covered, global_hosp_max = pd_formals$global_hosp_max, family_groups = nrow(family_groups))
#>    days_covered global_hosp_max   family_groups 
#>               5              30               6
stopifnot(
  identical(coverage[product_category == "A1", coverage], 0),
  identical(coverage[product_category == "C1", coverage], 1),
  sum(swereg::pre2dup_atc_parameters$partial_atc == "G03") == 1L,
  pd_formals$days_covered == 5,
  pd_formals$global_hosp_max == 30,
  nrow(family_groups) == 6L,
  all(family_groups$product_category %in% rec)
)
```

PRE2DUP splits the 6 groups of `pre2dup_groups_20261206.csv` further by
product family, and all 6 are in the recommended set.

**Claim.** In the PRE2DUP categories, a licence dispensation of oral 100
mg progesterone counts as one licence unit, whatever its number of
packs. The duration rule drops it. The woman takes Divigel every 28
days, 21 dispensations of 28 DDD. She has one licence dispensation of
Utrogest on 2020-06-01, under the recommended set. The output counts her
weeks of `estrogen_progesterone_bioidentical`.

``` r
licence_woman <- function(antal) {
  divigel <- data.table(
    lopnr = 1L, edatum = monday + 28L * (0:20), atc = "G03CA03", produkt = "Divigel",
    fddd = 28, lnmn = "Divigel, gel 0,1 %", antal = 1, lform = "Gel"
  )
  utrogest <- data.table(
    lopnr = 1L, edatum = as.Date("2020-06-01"), atc = "G03DA04", produkt = "Utrogest",
    fddd = NA_real_, lnmn = "Utrogest, kapsel, mjuk 100 mg", antal = antal, lform = "Kapsel, mjuk"
  )
  return(toy(rbind(divigel, utrogest), 104L, rec))
}
one_pack <- licence_woman(1)
three_packs <- licence_woman(3)
sapply(list(one_pack = one_pack, three_packs = three_packs), function(skel) {
  c(approach3 = sum(skel$approach3 == bio), approachpre2dup3 = sum(skel$approachpre2dup3 == bio))
})
#>                  one_pack three_packs
#> approach3               0           0
#> approachpre2dup3       14          14
one_pack[approachpre2dup3 == bio, range(isoyearweek)]
#> [1] "2020-23" "2020-36"
stopifnot(
  sum(one_pack$approach3 == bio) == 0L,
  identical(one_pack[approachpre2dup3 == bio, isoyearweek], sprintf("2020-%02d", 23:36)),
  identical(three_packs$approachpre2dup3, one_pack$approachpre2dup3)
)
```

The test file checks the licence table against the design.

## 3. Durations and ISO-week boundaries

**Claim.** Outside PRE2DUP, a dispensation on `edatum` for `d` days
covers `edatum` to `edatum + d - 1`. A week is exposed if that interval
covers at least one of its days. Overlapping intervals of one category
are combined, and supply left at a refill is not carried forward.

The chunk gives one day of Divigel on a Sunday, then two days from that
Sunday. It refills a 10-week supply in week 9 for 4 weeks. A 10-week
supply dispensed 4 weeks before the skeleton starts reads as starting in
week 1.

``` r
on_sunday <- function(fddd) rx("Divigel", 1, fddd = fddd)[, edatum := monday + 6L][]
one_day <- toy(on_sunday(1))
two_days <- toy(on_sunday(2))
refill <- toy(rbind(rx("Divigel", 1, 10), rx("Divigel", 9, 4)))
early <- toy(rx("Divigel", -3, 10))
lapply(list(one_day = one_day, two_days = two_days, refill = refill, early = early), episodes, col = "A1")
#> $one_day
#>     from    to weeks  level
#>    <int> <int> <int> <lgcl>
#> 1:     1     1     1   TRUE
#> 2:     2    40    39  FALSE
#> 
#> $two_days
#>     from    to weeks  level
#>    <int> <int> <int> <lgcl>
#> 1:     1     2     2   TRUE
#> 2:     3    40    38  FALSE
#> 
#> $refill
#>     from    to weeks  level
#>    <int> <int> <int> <lgcl>
#> 1:     1    12    12   TRUE
#> 2:    13    40    28  FALSE
#> 
#> $early
#>     from    to weeks  level
#>    <int> <int> <int> <lgcl>
#> 1:     1     6     6   TRUE
#> 2:     7    40    34  FALSE
stopifnot(
  identical(which(one_day$A1), 1L),
  identical(which(two_days$A1), 1:2),
  identical(which(refill$A1), 1:12),
  identical(which(early$A1), 1:6),
  identical(early[[ap(1)]][1:7], rep(c("systemic_mht", none), c(6L, 1L)))
)
```

**Claim.** The levonorgestrel intrauterine systems (`E1`) and the
implant Jadelle (`D3`) take fixed durations from the codebook’s
`MHT_groups` sheet, whatever their `fddd`.

``` r
groups <- setDT(readxl::read_excel(codebook, sheet = "MHT_groups", col_types = "text"))[!is.na(Preparatnamn)]
knitr::kable(groups[!is.na(FDDD), .(Preparatnamn, Subgrupp, FDDD)])
```

| Preparatnamn | Subgrupp | FDDD |
|:-------------|:---------|:-----|
| Jadelle      | D3       | 1680 |
| Jaydess      | E1       | 1008 |
| Kyleena      | E1       | 1680 |
| Levosert     | E1       | 1680 |
| Levosertone  | E1       | 1680 |
| Mirena       | E1       | 1680 |

``` r
stopifnot(nrow(groups[!is.na(FDDD)]) == 6L, groups[Preparatnamn == "Jadelle", FDDD] == "1680")
```

The next chunk dispenses each product once, with `fddd = 1`, and counts
its weeks.

``` r
iud <- ptab[classification == "E1", unique(produkt_raw)]
jadelle_weeks <- sum(toy(rx("Jadelle", 1, fddd = 1), 250L)$D3)
jadelle_weeks
#> [1] 240
iud_days <- groups[Preparatnamn %in% iud, .(produkt = Preparatnamn, days = as.numeric(FDDD))]
iud_days[, weeks := vapply(produkt, function(p) sum(toy(rx(p, 1, fddd = 1), 250L)$E1), integer(1))]
iud_days
#>        produkt  days weeks
#>         <char> <num> <int>
#> 1:     Jaydess  1008   144
#> 2:     Kyleena  1680   240
#> 3:    Levosert  1680   240
#> 4: Levosertone  1680   240
#> 5:      Mirena  1680   240
stopifnot(
  jadelle_weeks == 1680 / 7,
  setequal(iud_days$produkt, iud),
  all(iud_days$weeks == iud_days$days / 7),
  identical(iud_days[days == 1008, produkt], "Jaydess"),
  setequal(iud_days[days == 1680, produkt], setdiff(iud, "Jaydess"))
)
```

**Claim.** A sequential progestogen takes whole 28-day months. For each
such product, the codebook gives `minimum_monthly_dose`, the days of
supply in one month, and `minimum_months`. The duration is
`floor(fddd / minimum_monthly_dose)` months of 28 days. A dispensation
under `minimum_months` gets no period of use. Two Utrogestan rules are
keyed on the strength in `lnmn`.

``` r
knitr::kable(groups[
  !is.na(minimum_monthly_dose),
  .(Preparatnamn, Subgrupp, minimum_monthly_dose, minimum_months, strength_mg_min, strength_mg_max)
])
```

| Preparatnamn | Subgrupp | minimum_monthly_dose | minimum_months | strength_mg_min | strength_mg_max |
|:---|:---|:---|:---|:---|:---|
| Crinone | C1 | 12 | 1 | NA | NA |
| Cyclogest | C1 | 3.33 | 3 | NA | NA |
| Lutinus | C1 | 8 | 3 | NA | NA |
| Utrogestan | C1 | 28 | 1 | NA | 150 |
| Utrogestan | C1 | 12 | 1 | 150 | NA |
| Progesteron MIC APL | C1 | 3.33 | 3 | NA | NA |
| Desogestrel | C3 | 4 | 3 | NA | NA |
| Cerazette | C3 | 4 | 3 | NA | NA |
| Azalia | C3 | 4 | 3 | NA | NA |
| Gestrina | C3 | 4 | 3 | NA | NA |
| Velavel | C3 | 4 | 3 | NA | NA |
| Vinelle | C3 | 4 | 3 | NA | NA |
| Zarelle | C3 | 4 | 3 | NA | NA |
| Primolut-Nor | C4 | 4.66 | 3 | NA | NA |
| Provera | C4 | 4 | 3 | NA | NA |
| Orgametril | C4 | 4 | 3 | NA | NA |
| Gestapuran | C4 | 4 | 3 | NA | NA |
| Duphaston | C5 | 12 | 1 | NA | NA |

The next chunk counts the weeks of one dispensation per case. Divigel
has no whole-months rule. `Utrogest` takes the Utrogestan rules.

``` r
month_cases <- data.table(
  produkt = c("Divigel", "Cerazette", "Provera", "Provera", "Utrogestan", "Utrogestan", "Utrogest", "Mirena"),
  lnmn = c(NA, NA, NA, NA, UTROGESTAN, "Utrogestan, kapsel, mjuk 200 mg", "Utrogest, kapsel, mjuk 100 mg", NA),
  fddd = c(90, 28, 28, 8, 30, 30, 30, 1)
)
month_cases[, weeks := vapply(seq_len(.N), function(i) {
  skel <- toy(rx(produkt[i], 1, lnmn = lnmn[i], fddd = fddd[i]), 250L)
  return(sum(skel[[cat_of(produkt[i])]]))
}, integer(1))]
month_cases
#>       produkt                            lnmn  fddd weeks
#>        <char>                          <char> <num> <int>
#> 1:    Divigel                            <NA>    90    13
#> 2:  Cerazette                            <NA>    28    28
#> 3:    Provera                            <NA>    28    28
#> 4:    Provera                            <NA>     8     0
#> 5: Utrogestan Utrogestan, kapsel, mjuk 100 mg    30     4
#> 6: Utrogestan Utrogestan, kapsel, mjuk 200 mg    30     8
#> 7:   Utrogest   Utrogest, kapsel, mjuk 100 mg    30     4
#> 8:     Mirena                            <NA>     1   240
stopifnot(identical(month_cases$weeks, c(13L, 28L, 28L, 0L, 4L, 8L, 4L, 240L)))
```

Provera at 8 days reaches two months, under the three it needs. The test
file checks the drop warning.

## 4. Approach rules and their exceptions

**Claim.** The codebook’s `post_grouping` sheet defines each approach as
a set of rules. A rule lights its variable in a week that carries all of
its required categories (`includes1`, `includes2`) and none of its
excluded ones (`doesnotinclude*`). Approaches 4, 5 and 6 read no
category that approaches 1 to 3 do not read.

``` r
pg <- setDT(suppressMessages(readxl::read_excel(codebook, sheet = "post_grouping", col_types = "text")))
pg <- pg[!is.na(approach)]
ex_cols <- grep("^doesnotinclude", names(pg), value = TRUE)
read_by <- function(x) cat_order(na.omit(unlist(x[, c("includes1", "includes2", ex_cols), with = FALSE])))
read <- read_by(pg)
read
#>  [1] "A1"  "A2"  "A3"  "A4"  "A5"  "A6"  "B1"  "B2"  "B3"  "B4"  "B5"  "B6" 
#> [13] "B7"  "B8"  "B9"  "B10" "B11" "B12" "C1"  "C2"  "C3"  "C4"  "C5"  "D1" 
#> [25] "D2"  "D3"  "E1"  "F1"  "I1"  "I2"
stopifnot(
  identical(read, read_by(pg[!approach %chin% c("4", "5", "6")])),
  all(read_by(pg[approach %chin% c("4", "5", "6")]) %in% read)
)
```

**Claim.** Three grid categories, `A7`, `D4` and `H1`, are read by no
rule. They never change exposure.

``` r
categories <- grep("^[A-I][0-9]+$", names(toy(rx("Divigel", 1, 2), 2L)), value = TRUE)
setdiff(categories, read)
#> [1] "A7" "D4" "H1"
stopifnot(length(categories) == 33L, identical(setdiff(categories, read), c("A7", "D4", "H1")), !"G1" %in% categories)
```

**Claim.** A progestogen counts as MHT only in a week with an oral or
transdermal oestrogen. Approach 4 pairs an oestrogen with a progesterone
partner (`C1`, `C5`) or another partner. The chunk dispenses one product
of each partner category alone, then with Progynon (`A2`), and shows the
level in weeks 1 to 8.

``` r
# from chunk rule-table
pair_in <- function(a, v) cat_order(na.omit(pg[approach == a & variable == v & !is.na(includes2), includes2]))
progesterone <- pair_in("4", "oral_estrogen_progesterone")
other_pg <- pair_in("4", "oral_estrogen_other_progestogen")
expected_partners <- unique(c(progesterone, other_pg))
partners <- data.table(
  produkt = c("Utrogestan", "Duphaston", "Cerazette", "Provera", "Depo-Provera", "Nexplanon", "Jadelle",
              "Mirena", "Mini-Pe", "Exlutena"),
  fddd = c(56, 24, 12, 12, 84, 84, 1, 1, 56, 56),
  lnmn = c(UTROGESTAN, rep(NA, 9))
)
partners[, category := vapply(produkt, cat_of, "")]
paired <- partners[, {
  alone <- toy(rx(produkt, 1, lnmn = lnmn, fddd = fddd))
  with_a2 <- toy(rbind(rx(produkt, 1, lnmn = lnmn, fddd = fddd), rx("Progynon", 1, 8)))
  stopifnot(all(alone[[category]][1:8]))
  .(alone = toString(unique(level_in(alone, 1:8))), with_progynon = toString(unique(level_in(with_a2, 1:8))))
}, by = .(produkt, category)]
knitr::kable(paired)
```

| produkt      | category | alone             | with_progynon                   |
|:-------------|:---------|:------------------|:--------------------------------|
| Utrogestan   | C1       | local_or_none_mht | oral_estrogen_progesterone      |
| Duphaston    | C5       | local_or_none_mht | oral_estrogen_progesterone      |
| Cerazette    | C3       | local_or_none_mht | oral_estrogen_other_progestogen |
| Provera      | C4       | local_or_none_mht | oral_estrogen_other_progestogen |
| Depo-Provera | D1       | local_or_none_mht | oral_estrogen_other_progestogen |
| Nexplanon    | D2       | local_or_none_mht | oral_estrogen_other_progestogen |
| Jadelle      | D3       | local_or_none_mht | oral_estrogen_other_progestogen |
| Mirena       | E1       | local_or_none_mht | oral_estrogen_other_progestogen |
| Mini-Pe      | I1       | local_or_none_mht | oral_estrogen_other_progestogen |
| Exlutena     | I2       | local_or_none_mht | oral_estrogen_other_progestogen |

``` r
stopifnot(
  setequal(unique(partners$category), expected_partners),
  !anyDuplicated(partners$category),
  is.character(partners$category), "D3" %in% partners$category,
  "I1" %in% partners$category, "I2" %in% partners$category,
  all(paired$alone == none),
  identical(paired$with_progynon, fifelse(paired$category %in% progesterone,
    "oral_estrogen_progesterone", "oral_estrogen_other_progestogen"))
)
```

**Claim.** Prolutex (`C2`, injected progesterone) is excluded from
approach 4. It is in no pair, and the `estrogen_only` rule excludes it.
A week of Prolutex with an oestrogen is therefore the reference level.
Approach 3 reads the same week as `estrogen_progesterone_synthetic`. The
output lists the categories that no approach 4 rule includes, then the
level under approaches 3 to 5.

``` r
four <- pg[approach == "4" & !is.na(includes1)]
read4 <- cat_order(c(four$includes1, na.omit(four$includes2)))
with_c2 <- toy(rbind(rx("Prolutex", 1, 8), rx("Progynon", 1, 8)))
setdiff(legend$category, read4)
#> [1] "A3" "A4" "A5" "A7" "C2" "G1" "H1"
vapply(c(approach3 = 3, approach4 = 4, approach5 = 5), function(n) toString(unique(level_in(with_c2, 1:8, n))), "")
#>                         approach3                         approach4 
#> "estrogen_progesterone_synthetic"               "local_or_none_mht" 
#>                         approach5 
#>               "local_or_none_mht"
stopifnot(
  identical(setdiff(legend$category, read4), c("A3", "A4", "A5", "A7", "C2", "G1", "H1")),
  !"C2" %in% expected_partners,
  "C2" %in% unlist(four[variable == "estrogen_only", ex_cols, with = FALSE]),
  all(with_c2$C2[1:8]),
  all(level_in(with_c2, 1:8, 4) == none),
  all(level_in(with_c2, 1:8, 5) == none),
  all(level_in(with_c2, 1:8, 3) == syn)
)
```

**Claim.** Approach 5 pools the routes and gives oestrogen with a
levonorgestrel intrauterine system (`E1`) its own level. The chunk runs
each product for weeks 1 to 8, and a separate progestogen together with
Divigel.

``` r
a5_cases <- data.table(
  produkt = c("Divigel", "Progynon", "Activelle", "Estalis", "Femoston", "Femostonconti",
              "Utrogestan", "Provera", "Mini-Pe", "Mirena", "Jaydess", "Prolutex"),
  fddd = c(56, 56, 56, 56, 56, 56, 56, 12, 56, 1, 1, 56),
  lnmn = c(rep(NA, 6), UTROGESTAN, rep(NA, 5)),
  with_divigel = rep(c(FALSE, TRUE), c(6L, 6L))
)
a5_levels <- a5_cases[, {
  input <- rx(produkt, 1, lnmn = lnmn, fddd = fddd)
  if (with_divigel) input <- rbind(input, rx("Divigel", 1, 8))
  skel <- toy(input)
  stopifnot(all(skel[[cat_of(produkt)]][1:8]))
  .(approach5 = toString(unique(level_in(skel, 1:8, 5))))
}, by = .(produkt, category = vapply(produkt, cat_of, ""), with_divigel)]
knitr::kable(a5_levels)
```

| produkt       | category | with_divigel | approach5                  |
|:--------------|:---------|:-------------|:---------------------------|
| Divigel       | A1       | FALSE        | estrogen_only              |
| Progynon      | A2       | FALSE        | estrogen_only              |
| Activelle     | B2       | FALSE        | estrogen_other_progestogen |
| Estalis       | B1       | FALSE        | estrogen_other_progestogen |
| Femoston      | B11      | FALSE        | estrogen_progesterone      |
| Femostonconti | B4       | FALSE        | estrogen_progesterone      |
| Utrogestan    | C1       | TRUE         | estrogen_progesterone      |
| Provera       | C4       | TRUE         | estrogen_other_progestogen |
| Mini-Pe       | I1       | TRUE         | estrogen_other_progestogen |
| Mirena        | E1       | TRUE         | estrogen_iud               |
| Jaydess       | E1       | TRUE         | estrogen_iud               |
| Prolutex      | C2       | TRUE         | local_or_none_mht          |

``` r
stopifnot(identical(a5_levels$approach5, rep(
  c("estrogen_only", "estrogen_other_progestogen", "estrogen_progesterone", "estrogen_other_progestogen",
    "estrogen_iud", none),
  c(2L, 2L, 3L, 2L, 2L, 1L)
)))
```

**Claim.** An intrauterine system dispensed during an oestrogen episode
changes the level in the week of the dispensation, and creates no stop.
The woman takes Divigel for weeks 1 to 20 and collects Mirena in week 5.

``` r
iud_start <- toy(rbind(rx("Divigel", 1, 20), rx("Mirena", 5, fddd = 1)))
episodes(iud_start, rd(5))
#>     from    to weeks         level
#>    <int> <int> <int>        <char>
#> 1:     1     4     4 estrogen_only
#> 2:     5    20    16  estrogen_iud
#> 3:    21    40    20       exclude
stopifnot(
  identical(which(iud_start$E1), 5:40),
  identical(iud_start[[ap(5)]], rep(c("estrogen_only", "estrogen_iud", none), c(4L, 16L, 20L))),
  identical(iud_start[[ap(4)]], rep(c("estrogen_only", "transdermal_estrogen_other_progestogen", none), c(4L, 16L, 20L))),
  identical(iud_start[[rd(5)]], rep(c("estrogen_only", "estrogen_iud", "exclude"), c(4L, 16L, 20L)))
)
```

The `estrogen_only` rule excludes `E1`, so `estrogen_iud` replaces it
from week 5. Both levels are active, so the `single` variant keeps her.

**Claim.** The intrauterine system counts for its full fixed duration,
because the register shows no removal. The woman collects one device in
week 1 and takes Divigel for weeks 150 to 157.

``` r
window <- lapply(c(Mirena = "Mirena", Jaydess = "Jaydess"), function(p) toy(rbind(rx(p, 1, fddd = 1), rx("Divigel", 150, 8)), 200L))
vapply(window, function(skel) toString(unique(level_in(skel, 150:157, 5))), "")
#>          Mirena         Jaydess 
#>  "estrogen_iud" "estrogen_only"
stopifnot(
  identical(which(window$Mirena$E1), 1:200),
  identical(which(window$Jaydess$E1), 1:144),
  all(level_in(window$Mirena, 150:157, 5) == "estrogen_iud"),
  all(level_in(window$Jaydess, 150:157, 5) == "estrogen_only")
)
```

**Claim.** Approach 6 is approach 1 with local treatment (`A3`, `A4`,
`A5`) as a separate level. A week with local treatment and another level
of approach 6 takes that other level. The chunk runs one product of each
local category alone, with Divigel (`A1`) and with Livial (`F1`), for
weeks 1 to 8.

``` r
local_products <- c("Vagifem", "Ovesterin", "Intrarosa", "Oestriol Aspen")
level_of <- function(lmed, n) toString(unique(level_in(toy(lmed), 1:8, n)))
a6_levels <- rbindlist(lapply(local_products, function(p) {
  alone <- toy(rx(p, 1, 8))
  stopifnot(all(alone[[cat_of(p)]][1:8]))
  return(data.table(
    produkt = p, category = cat_of(p),
    approach1 = toString(unique(level_in(alone, 1:8, 1))),
    alone = toString(unique(level_in(alone, 1:8, 6))),
    with_divigel = level_of(rbind(rx(p, 1, 8), rx("Divigel", 1, 8)), 6),
    with_livial = level_of(rbind(rx(p, 1, 8), rx("Livial", 1, 8)), 6)
  ))
}))
knitr::kable(a6_levels)
```

| produkt        | category | approach1         | alone     | with_divigel | with_livial |
|:---------------|:---------|:------------------|:----------|:-------------|:------------|
| Vagifem        | A3       | local_or_none_mht | local_mht | systemic_mht | tibolone    |
| Ovesterin      | A4       | local_or_none_mht | local_mht | systemic_mht | tibolone    |
| Intrarosa      | A4       | local_or_none_mht | local_mht | systemic_mht | tibolone    |
| Oestriol Aspen | A5       | local_or_none_mht | local_mht | systemic_mht | tibolone    |

``` r
stopifnot(
  identical(a6_levels$category, c("A3", "A4", "A4", "A5")),
  all(a6_levels$approach1 == none),
  all(a6_levels$alone == "local_mht"),
  all(a6_levels$with_divigel == "systemic_mht"),
  all(a6_levels$with_livial == "tibolone")
)
```

**Claim.** Local treatment that continues after systemic treatment gives
different answers under approaches 1 and 6. The woman takes Divigel for
weeks 1 to 10 and Vagifem for weeks 1 to 20. Only approach 1 ends her
episode in week 10.

``` r
to_local <- toy(rbind(rx("Divigel", 1, 10), rx("Vagifem", 1, 20)))
episodes(to_local, rd(6))
#>     from    to weeks        level
#>    <int> <int> <int>       <char>
#> 1:     1    10    10 systemic_mht
#> 2:    11    20    10    local_mht
#> 3:    21    40    20      exclude
episodes(to_local, rd(1))
#>     from    to weeks        level
#>    <int> <int> <int>       <char>
#> 1:     1    10    10 systemic_mht
#> 2:    11    40    30      exclude
stopifnot(
  identical(to_local[[ap(6)]], rep(c("systemic_mht", "local_mht", none6), c(10L, 10L, 20L))),
  identical(to_local[[rd(6)]], rep(c("systemic_mht", "local_mht", "exclude"), c(10L, 10L, 20L))),
  identical(to_local[[rd(1)]], rep(c("systemic_mht", "exclude"), c(10L, 30L)))
)
```

**Claim.** Weeks with none of the levels form the reference level:
`local_or_none_mht` in approaches 1 to 5, and `no_local_or_systemic_mht`
in approach 6. The function reads both from one map. A local episode
bridges a gap as any other episode does. The woman has a 3-week gap
between two Vagifem supplies.

``` r
mht:::reference_levels_v20261105
#>                  approach1                  approach2 
#>        "local_or_none_mht"        "local_or_none_mht" 
#>                  approach3                  approach4 
#>        "local_or_none_mht"        "local_or_none_mht" 
#>                  approach5                  approach6 
#>        "local_or_none_mht" "no_local_or_systemic_mht"
local_gap <- toy(rbind(rx("Vagifem", 1, 8), rx("Vagifem", 12, 8)))
episodes(local_gap, ap(6))
#>     from    to weeks                    level
#>    <int> <int> <int>                   <char>
#> 1:     1    19    19                local_mht
#> 2:    20    40    21 no_local_or_systemic_mht
stopifnot(
  identical(unname(mht:::reference_levels_v20261105), c(rep(none, 5L), none6)),
  identical(which(local_gap$A3), c(1:8, 12:19)),
  identical(local_gap[[ap(6)]], rep(c("local_mht", none6), c(19L, 21L)))
)
```

**Claim.** A week with only injected oestrogen (`A7`) is the reference
level in every approach. The chunk runs each `A7` product alone for 10
weeks.

``` r
# from chunk methods-values
a7_alone <- rbindlist(lapply(ptab[classification == "A7", produkt_raw], function(p) {
  skel <- toy(rx(p, 1, 10))
  return(data.table(produkt = p, a7_weeks = sum(skel$A7),
                    approaches_1_to_5 = toString(unique(unlist(skel[, ap(1:5), with = FALSE]))),
                    approach6 = toString(unique(skel[[ap(6)]]))))
}))
a7_alone
#>               produkt a7_weeks approaches_1_to_5                approach6
#>                <char>    <int>            <char>                   <char>
#> 1:        Delestrogen       10 local_or_none_mht no_local_or_systemic_mht
#> 2: Estradiol Valerate       10 local_or_none_mht no_local_or_systemic_mht
#> 3:          Neofollin       10 local_or_none_mht no_local_or_systemic_mht
stopifnot(
  nrow(a7_alone) == 3L,
  all(a7_alone$a7_weeks == 10L),
  all(a7_alone$approaches_1_to_5 == none),
  all(a7_alone$approach6 == none6)
)
```

## 5. Bridging, competing levels and clashes

**Claim.** Within one treatment level, a gap of up to 4 weeks is
continued use. A gap of 5 weeks or more ends the episode. Bridging works
on the treatment variables, so the category column stays `FALSE` in a
bridged gap.

``` r
gap4 <- toy(rbind(rx("Divigel", 1, 10), rx("Divigel", 15, 6)))
gap5 <- toy(rbind(rx("Divigel", 1, 10), rx("Divigel", 16, 5)))
episodes(gap4, ap(1))
#>     from    to weeks             level
#>    <int> <int> <int>            <char>
#> 1:     1    20    20      systemic_mht
#> 2:    21    40    20 local_or_none_mht
episodes(gap5, ap(1))
#>     from    to weeks             level
#>    <int> <int> <int>            <char>
#> 1:     1    10    10      systemic_mht
#> 2:    11    15     5 local_or_none_mht
#> 3:    16    20     5      systemic_mht
#> 4:    21    40    20 local_or_none_mht
stopifnot(
  !any(gap4$A1[11:14]), all(gap4[[ap(1)]][1:20] == "systemic_mht"),
  !any(gap5$A1[11:15]), all(gap5[[ap(1)]][11:15] == none)
)
```

**Claim.** When two levels are in force in one week, the week takes the
level started most recently. The function judges this at ISO-week
resolution. The woman takes Progynon (`A2`) for 30 weeks and adds
Divigel (`A1`) from week 11 for 20 weeks.

``` r
switched <- toy(rbind(rx("Progynon", 1, 30), rx("Divigel", 11, 20)))
episodes(switched, ap(2))
#>     from    to weeks                level
#>    <int> <int> <int>               <char>
#> 1:     1    10    10     peroral_estrogen
#> 2:    11    30    20 transdermal_estrogen
#> 3:    31    40    10    local_or_none_mht
episodes(switched, ap(4))
#>     from    to weeks             level
#>    <int> <int> <int>            <char>
#> 1:     1    30    30     estrogen_only
#> 2:    31    40    10 local_or_none_mht
stopifnot(
  all(switched[[ap(1)]][1:30] == "systemic_mht"),
  identical(switched[[ap(2)]][1:31], rep(c("peroral_estrogen", "transdermal_estrogen", none), c(10L, 20L, 1L))),
  all(switched[[ap(4)]][1:30] == "estrogen_only")
)
```

Approach 4 reads `estrogen_only` throughout, because it splits by route
only for oestrogen with a progestogen.

**Claim.** An exclusion works the same way. The woman takes Divigel for
20 weeks and Utrogestan 100 mg from week 9 for 8 weeks. While `C1`
lasts, `estrogen_only` is unlit, because its rule excludes `C1`.

``` r
with_c1 <- toy(rbind(rx("Divigel", 1, 20), rx("Utrogestan", 9, 8, UTROGESTAN)))
episodes(with_c1, ap(4))
#>     from    to weeks                             level
#>    <int> <int> <int>                            <char>
#> 1:     1     8     8                     estrogen_only
#> 2:     9    16     8 transdermal_estrogen_progesterone
#> 3:    17    20     4                     estrogen_only
#> 4:    21    40    20                 local_or_none_mht
stopifnot(identical(with_c1[[ap(4)]][1:21], rep(
  c("estrogen_only", "transdermal_estrogen_progesterone", "estrogen_only", none), c(8L, 8L, 4L, 1L)
)))
```

**Claim.** An earlier level returns when the later one ends. Approach 4
has no level for a week with both progestogen types and an oestrogen, so
such a week lights two levels. The woman takes Progynon and Provera
(`C4`) for weeks 1 to 20, and adds Utrogestan 100 mg for weeks 5 to 12.

``` r
both <- toy(rbind(rx("Progynon", 1, 20), rx("Provera", 1, fddd = 20), rx("Utrogestan", 5, 8, UTROGESTAN)))
episodes(both, ap(4))
#>     from    to weeks                           level
#>    <int> <int> <int>                          <char>
#> 1:     1     4     4 oral_estrogen_other_progestogen
#> 2:     5    12     8      oral_estrogen_progesterone
#> 3:    13    20     8 oral_estrogen_other_progestogen
#> 4:    21    40    20               local_or_none_mht
stopifnot(
  all(both[5:12, C1 & C4]),
  all(level_in(both, 1:4) == "oral_estrogen_other_progestogen"),
  all(level_in(both, 5:12) == "oral_estrogen_progesterone"),
  all(level_in(both, 13:20) == "oral_estrogen_other_progestogen"),
  level_in(both, 21) == none
)
```

**Claim.** No rule pairs a combination product with a separate
progestogen. The woman takes Femoston (`B11`) for weeks 1 to 12 and
collects Provera alone in week 5, for weeks 5 to 16. In the second case
she also takes Progynon for weeks 5 to 16, and the pair `A2 + C4` wins.

``` r
to_provera <- toy(rbind(rx("Femoston", 1, 12), rx("Provera", 5, fddd = 12)))
to_pair <- toy(rbind(rx("Femoston", 1, 12), rx("Progynon", 5, 12), rx("Provera", 5, fddd = 12)))
episodes(to_provera, ap(4))
#>     from    to weeks                      level
#>    <int> <int> <int>                     <char>
#> 1:     1    12    12 oral_estrogen_progesterone
#> 2:    13    40    28          local_or_none_mht
episodes(to_pair, ap(4))
#>     from    to weeks                           level
#>    <int> <int> <int>                          <char>
#> 1:     1     4     4      oral_estrogen_progesterone
#> 2:     5    16    12 oral_estrogen_other_progestogen
#> 3:    17    40    24               local_or_none_mht
stopifnot(
  all(to_provera$C4[5:16]),
  all(level_in(to_provera, 1:12) == "oral_estrogen_progesterone"),
  all(level_in(to_provera, 13:40) == none),
  all(level_in(to_pair, 1:4) == "oral_estrogen_progesterone"),
  all(level_in(to_pair, 5:16) == "oral_estrogen_other_progestogen"),
  level_in(to_pair, 17) == none
)
```

**Claim.** An intrauterine system pairs with an oestrogen for its whole
fixed duration. The woman collects Mirena in week 1, and takes Divigel
for weeks 200 to 207 and 245 to 252.

``` r
mirena <- toy(rbind(rx("Mirena", 1, fddd = 1), rx("Divigel", 200, 8), rx("Divigel", 245, 8)), 260L)
episodes(mirena, ap(4))
#>     from    to weeks                                  level
#>    <int> <int> <int>                                 <char>
#> 1:     1   199   199                      local_or_none_mht
#> 2:   200   207     8 transdermal_estrogen_other_progestogen
#> 3:   208   244    37                      local_or_none_mht
#> 4:   245   252     8                          estrogen_only
#> 5:   253   260     8                      local_or_none_mht
stopifnot(
  all(mirena$E1[1:240]), !any(mirena$E1[241:260]),
  all(level_in(mirena, 200:207) == "transdermal_estrogen_other_progestogen"),
  all(level_in(mirena, 245:252) == "estrogen_only")
)
```

**Claim.** Under approach 5, an oestrogen week with an intrauterine
system and another progestogen lights two levels, `estrogen_iud` and
`estrogen_other_progestogen`. The more recent start wins. The woman
collects Mirena and takes Divigel for weeks 1 to 20, and adds Provera
for weeks 9 to 20.

``` r
iud_c4 <- toy(rbind(rx("Mirena", 1, fddd = 1), rx("Divigel", 1, 20), rx("Provera", 9, fddd = 12)))
episodes(iud_c4, ap(5))
#>     from    to weeks                      level
#>    <int> <int> <int>                     <char>
#> 1:     1     8     8               estrogen_iud
#> 2:     9    20    12 estrogen_other_progestogen
#> 3:    21    40    20          local_or_none_mht
stopifnot(
  identical(which(iud_c4$C4), 9:20),
  identical(iud_c4[[ap(5)]], rep(c("estrogen_iud", "estrogen_other_progestogen", none), c(8L, 12L, 20L)))
)
```

**Claim.** Levels started in the same week form the level
`clashingprescriptions`. The clash lasts until the end of that treatment
episode, beyond the overlap. The first woman takes Progynon on the
Monday and Divigel on the Friday of week 1. The second takes Progynon
for weeks 1 to 30 and Divigel for weeks 1 to 20.

``` r
# from chunk same-week
# from chunk methods-values
friday <- toy(rbind(rx("Progynon", 1, 10), rx("Divigel", 1, 10)[, edatum := monday + 4L]))
clashed <- toy(rbind(rx("Progynon", 1, 30), rx("Divigel", 1, 20)))
friday[[ap(2)]][1]
#> [1] "clashingprescriptions"
episodes(clashed, ap(2))
#>     from    to weeks                 level
#>    <int> <int> <int>                <char>
#> 1:     1    30    30 clashingprescriptions
#> 2:    31    40    10     local_or_none_mht
stopifnot(
  friday[[ap(2)]][1] == "clashingprescriptions",
  all(clashed[[ap(2)]][1:30] == "clashingprescriptions"),
  clashed[[ap(2)]][31] == none,
  identical(clashed[[rd(2)]][31], "exclude")
)
```

A clash ended with the overlap would read the second woman as a new user
in week 21. Week 31 is an ordinary stop.

**Claim.** Under approach 4, a woman who starts an oestrogen with both
progestogen types in one week clashes. The woman starts Divigel,
Utrogestan 100 mg and Provera on the same day, for weeks 1 to 12.

``` r
clash4 <- toy(rbind(rx("Divigel", 1, 12), rx("Utrogestan", 1, 12, UTROGESTAN), rx("Provera", 1, fddd = 12)))
episodes(clash4, ap(4))
#>     from    to weeks                 level
#>    <int> <int> <int>                <char>
#> 1:     1    12    12 clashingprescriptions
#> 2:    13    40    28     local_or_none_mht
stopifnot(all(level_in(clash4, 1:12) == "clashingprescriptions"), level_in(clash4, 13) == none)
```

**Claim.** A gap between two different levels is not bridged, so the
approach decides whether a route switch ends an episode. The woman takes
Progynon and Provera for weeks 1 to 12. After a 3-week gap she takes
Divigel and Provera for weeks 16 to 40.

``` r
route_gap <- toy(rbind(
  rx("Progynon", 1, 12), rx("Provera", 1, fddd = 12),
  rx("Divigel", 16, 25), rx("Provera", 16, fddd = 16), rx("Provera", 29, fddd = 12)
), 52L)
oral4 <- "oral_estrogen_other_progestogen"
td4 <- "transdermal_estrogen_other_progestogen"
data.table(approach = 2:5, weeks_13_to_15 = vapply(2:5, function(n) toString(unique(route_gap[[ap(n)]][13:15])), ""))
#>    approach                  weeks_13_to_15
#>       <int>                          <char>
#> 1:        2               local_or_none_mht
#> 2:        3 estrogen_progesterone_synthetic
#> 3:        4               local_or_none_mht
#> 4:        5      estrogen_other_progestogen
stopifnot(
  identical(which(route_gap$C4), c(1:12, 16:40)),
  identical(route_gap[[ap(3)]], rep(c(syn, none), c(40L, 12L))),
  identical(route_gap[[ap(5)]], rep(c("estrogen_other_progestogen", none), c(40L, 12L))),
  identical(route_gap[[ap(2)]], rep(c("peroral_estrogen", none, "transdermal_estrogen", none), c(12L, 3L, 25L, 12L))),
  identical(route_gap[[ap(4)]], rep(c(oral4, none, td4, none), c(12L, 3L, 25L, 12L))),
  identical(route_gap[[rd(4)]], rep(c(oral4, "exclude"), c(12L, 40L))),
  identical(route_gap[[rd(4, "multiple")]], rep(c(oral4, "exclude", td4, "exclude"), c(12L, 3L, 25L, 12L)))
)
```

Approaches 3 and 5 put both routes in one level, so the bridge fills the
gap. Approaches 2 and 4 give each route its own level, so the gap is
untreated. It is `exclude`, because her first episode ran 12 weeks. The
function has no separate argument for this gap.

## 6. Former use, restart and approach 3b

**Claim.** Under the three-year rule, the untreated weeks after an
episode are former use if the episode lasted at least 156 weeks, and
`exclude` otherwise. Every week before her first treatment stays
`local_or_none_mht`. Each woman starts Divigel in week 5, one for 155
weeks and one for 156.

``` r
short <- toy(rx("Divigel", 5, 155), 200L)
long <- toy(rx("Divigel", 5, 156), 200L)
episodes(short, rd(1))
#>     from    to weeks             level
#>    <int> <int> <int>            <char>
#> 1:     1     4     4 local_or_none_mht
#> 2:     5   159   155      systemic_mht
#> 3:   160   200    41           exclude
episodes(long, rd(1))
#>     from    to weeks             level
#>    <int> <int> <int>            <char>
#> 1:     1     4     4 local_or_none_mht
#> 2:     5   160   156      systemic_mht
#> 3:   161   200    40        previous3y
stopifnot(
  all(short[[rd(1)]][1:4] == none),
  all(short[[rd(1)]][160:200] == "exclude"),
  all(long[[rd(1)]][161:200] == "previous3y")
)
```

**Claim.** Under approach 6, both rules apply to an episode of local
treatment as to any other episode. The chunk repeats the test with
Vagifem. Approach 1 reads both women as untreated in every week.

``` r
short_local <- toy(rx("Vagifem", 5, 155), 200L)
long_local <- toy(rx("Vagifem", 5, 156), 200L)
episodes(short_local, rd(6))
#>     from    to weeks                    level
#>    <int> <int> <int>                   <char>
#> 1:     1     4     4 no_local_or_systemic_mht
#> 2:     5   159   155                local_mht
#> 3:   160   200    41                  exclude
episodes(long_local, rd(6))
#>     from    to weeks                    level
#>    <int> <int> <int>                   <char>
#> 1:     1     4     4 no_local_or_systemic_mht
#> 2:     5   160   156                local_mht
#> 3:   161   200    40               previous3y
stopifnot(
  identical(short_local[[rd(6, "multiple")]], rep(c(none6, "local_mht", "exclude"), c(4L, 155L, 41L))),
  identical(long_local[[rd(6, "multiple")]], rep(c(none6, "local_mht", "previous3y"), c(4L, 156L, 40L))),
  all(short_local[[rd(6, "multiple", "prevany")]][160:200] == "previousany"),
  all(c(short_local[[rd(1)]], long_local[[rd(1)]]) == none)
)
```

**Claim.** Under the any-duration rule, the untreated weeks are former
use after an episode of any length. The two rules decide differently
only after an episode shorter than 156 weeks: `prev3y` gives `exclude`
and `prevany` gives `previousany`. After any other episode both keep the
weeks as former use, with the values `previous3y` and `previousany`. The
chunk adds two women. One takes Divigel for weeks 5 to 14, the other for
weeks 1 to 10 and 21 to 30.

``` r
ten <- toy(rx("Divigel", 5, 10), 40L)
restart <- toy(rbind(rx("Divigel", 1, 10), rx("Divigel", 21, 10)), 40L)
side_by_side <- function(skel, variant) {
  x <- skel[, .(week, prev3y = get(rd(1, variant, "prev3y")), prevany = get(rd(1, variant, "prevany")))]
  return(x[, .(from = week[1], to = week[.N], weeks = .N), by = .(prev3y, prevany, run = rleid(prev3y, prevany))][, run := NULL][])
}
side_by_side(restart, "single")
#>          prev3y      prevany  from    to weeks
#>          <char>       <char> <int> <int> <int>
#> 1: systemic_mht systemic_mht     1    10    10
#> 2:      exclude  previousany    11    20    10
#> 3:      exclude      exclude    21    40    20
side_by_side(restart, "multiple")
#>          prev3y      prevany  from    to weeks
#>          <char>       <char> <int> <int> <int>
#> 1: systemic_mht systemic_mht     1    10    10
#> 2:      exclude  previousany    11    20    10
#> 3: systemic_mht systemic_mht    21    30    10
#> 4:      exclude  previousany    31    40    10
stopifnot(
  identical(ten[[rd(1)]], rep(c(none, "systemic_mht", "exclude"), c(4L, 10L, 26L))),
  identical(ten[[rd(1, rule = "prevany")]], rep(c(none, "systemic_mht", "previousany"), c(4L, 10L, 26L))),
  all(short[[rd(1, rule = "prevany")]][160:200] == "previousany"),
  identical(long[[rd(1, rule = "prevany")]], sub("previous3y", "previousany", long[[rd(1)]], fixed = TRUE)),
  identical(restart[[rd(1)]], rep(c("systemic_mht", "exclude"), c(10L, 30L))),
  identical(restart[[rd(1, rule = "prevany")]], rep(c("systemic_mht", "previousany", "exclude"), c(10L, 10L, 20L))),
  identical(restart[[rd(1, "multiple")]], rep(c("systemic_mht", "exclude", "systemic_mht", "exclude"), c(10L, 10L, 10L, 10L))),
  identical(restart[[rd(1, "multiple", "prevany")]], rep(c("systemic_mht", "previousany", "systemic_mht", "previousany"), each = 10L))
)
```

In the single-episode variant, both rules exclude every week from the
second initiation. In the multiple-episode variant she re-enters
`systemic_mht` under both rules, and each rule applies to each episode.

**Claim.** A move to injected oestrogen is a stop, because a week of
`A7` alone is the reference level. The woman takes Divigel for 10 weeks,
then Neofollin for 10 weeks.

``` r
to_a7 <- toy(rbind(rx("Divigel", 1, 10), rx("Neofollin", 11, 10)))
episodes(to_a7, rd(1))
#>     from    to weeks        level
#>    <int> <int> <int>       <char>
#> 1:     1    10    10 systemic_mht
#> 2:    11    40    30      exclude
stopifnot(
  all(to_a7$A7[11:20]),
  identical(to_a7[[ap(1)]], rep(c("systemic_mht", none), c(10L, 30L))),
  identical(to_a7[[rd(1)]], rep(c("systemic_mht", "exclude"), c(10L, 30L))),
  identical(to_a7[[rd(4)]], rep(c("estrogen_only", "exclude"), c(10L, 30L)))
)
```

**Claim.** Approach 3b is approach 3 with the two
`estrogen_progesterone` levels joined into one. A switch between the two
creates no former-use week. The woman takes Femoston (`B11`, the
bioidentical level) for 10 weeks, then Cyclabil (`B12`, the synthetic
level) for 10 weeks.

``` r
switcher <- toy(rbind(rx("Femoston", 1, 10), rx("Cyclabil", 11, 10)))
episodes(switcher, rd(3))
#>     from    to weeks                              level
#>    <int> <int> <int>                             <char>
#> 1:     1    10    10 estrogen_progesterone_bioidentical
#> 2:    11    20    10    estrogen_progesterone_synthetic
#> 3:    21    40    20                            exclude
episodes(switcher, rd("3b"))
#>     from    to weeks                 level
#>    <int> <int> <int>                <char>
#> 1:     1    20    20 estrogen_progesterone
#> 2:    21    40    20               exclude
stopifnot(
  identical(switcher[[ap(3)]][1:20], rep(c(bio, syn), c(10L, 10L))),
  identical(switcher[[rd(3)]], rep(c(bio, syn, "exclude"), c(10L, 10L, 20L))),
  identical(switcher[[rd("3b")]], rep(c("estrogen_progesterone", "exclude"), c(20L, 20L))),
  identical(switcher[[rd("3b", "multiple", "prevany")]], sub("^estrogen_progesterone_.*", "estrogen_progesterone", switcher[[rd(3, "multiple", "prevany")]]))
)
```

The test file runs the exposure step a second time on the joined levels,
and checks that the result equals the `rd_approach3b` columns.
