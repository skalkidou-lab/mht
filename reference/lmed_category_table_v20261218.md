# The category table of add_lmed_v20261218()

Returns the value of \[lmed_category_table_v20261207()\] for the same
arguments. \[add_lmed_v20261218()\] reads the product table and the
approach rules of \[add_lmed_v20261207()\], so the categories, the
products and the levels are the same.

## Usage

``` r
lmed_category_table_v20261218(pre2dup_categories, approaches = c("1", "3b"))
```

## Arguments

- pre2dup_categories:

  The \`pre2dup_categories\` argument of \[add_lmed_v20261207()\]. Each
  element MUST name a grid category. The function refuses \`D3\` and
  \`E1\`, as \[add_lmed_v20261207()\] does.

- approaches:

  A character vector of approaches: \`"1"\` to \`"6"\`, or \`"3b"\`.
  Approach \`"3b"\` is approach 3 with its two levels of oestrogen with
  a progestogen combined into one.

## Value

The \`data.table\` of \[lmed_category_table_v20261207()\].

## Examples

``` r
# The recommended pre2dup_categories: every grid category except D2, D3 and E1.
grid <- c(
  paste0("A", 1:7), paste0("B", 1:12), paste0("C", 1:5), paste0("D", 1:4),
  "E1", "F1", "H1", "I1", "I2"
)
rec <- setdiff(grid, c("D2", "D3", "E1"))
tab <- lmed_category_table_v20261218(rec)
tab[category %in% c("A1", "C1", "G1")]
#>    category                            meaning
#>      <char>                             <char>
#> 1:       A1            oestrogens, transdermal
#> 2:       C1 progestogens, vaginal progesterone
#> 3:       G1 oestrogens with bazedoxifene, oral
#>                                                                                                                                                                                                    products
#>                                                                                                                                                                                                      <char>
#> 1: Climara, Climara®, Dermestril, Divigel®, Estradot, Estradot 25, Estradot®, Estramon 100, Estramon 25, Estramon 75, Estrogel, Evopad, Evorel, Evorel 25, Evorel 50, Evorel®, FemSeven, Lenzetto, Oesclim®
#> 2:          Crinone, Crinone®, Cyclogest†, compounded progesterone†, Gepretix, Lugesteron†, Lutinus, Progesteron, Progesteron MIC APL, Progesteron Streuli, Utrogest, Utrogestan, Utrogestan 100mg Capsules
#> 3:                                                                                                                                                                                                  DUAVIVE
#>    periods         level_1
#>     <char>          <char>
#> 1: PRE2DUP    systemic MHT
#> 2: PRE2DUP reference level
#> 3:    None reference level
#>                                                                                            level_3b
#>                                                                                              <char>
#> 1: oestrogen alone; with C1, C2, C3, C4, C5, D1, D2, D3, E1, I1 or I2: oestrogen with a progestogen
#> 2:                                                  with A1, A2 or A6: oestrogen with a progestogen
#> 3:                                                                                  reference level
```
