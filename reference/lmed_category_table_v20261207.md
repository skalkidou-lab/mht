# The category table of add_lmed_v20261207()

Returns one row per category that holds a product, plus Duavive
(\`G1\`). Each row gives the meaning of the category, its products, the
method for its periods of use, and its level under each element of
\`approaches\`.

## Usage

``` r
lmed_category_table_v20261207(pre2dup_categories, approaches = c("1", "3b"))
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

A \`data.table\` with the columns \`category\`, \`meaning\`,
\`products\`, \`periods\` and one \`level\_\<a\>\` column per element of
\`approaches\`.

## Details

The function reads \`product_table_20261105.xlsx\` and the approach
rules of \`dataDictionary20261105.xlsx\`. These are the two workbooks
that \[add_lmed_v20261207()\] reads. The suffix \`v20261207\` names that
function.

The columns are:

\- \`category\`: the category code. The rows follow the order A1 to A7,
B1 to B12, C1 and onward. - \`meaning\`: the \`classification_meaning\`
of the product table. The function removes a final parenthesis and each
comma-separated clause that names an ATC code. - \`products\`: the
unique \`produkt_raw\` names, separated by commas. A product that the
table flags with \`exclude_entire_person\` carries a dagger. A flagged
product whose raw name holds an ATC code or a comma takes a short
name. - \`periods\`: \`"PRE2DUP"\` for a category in
\`pre2dup_categories\`, \`"Duration rule"\` for another grid category,
and \`"None"\` for Duavive. - \`level\_\<a\>\`, one column per element
of \`approaches\`: the level that the category gives. A category that
gives a level alone gives that level. A category that gives a level only
with another category gives \`"with \<the other categories\>:
\<level\>"\`. A category in no rule gives \`"reference level"\`.

The function stops when a row of the product table names a category and
no product.

## Examples

``` r
# The recommended pre2dup_categories: every grid category except seven.
grid <- c(
  paste0("A", 1:7), paste0("B", 1:12), paste0("C", 1:5), paste0("D", 1:4),
  "E1", "F1", "H1", "I1", "I2"
)
rec <- setdiff(grid, c("C1", "C3", "C4", "C5", "D2", "D3", "E1"))
tab <- lmed_category_table_v20261207(rec)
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
#>          periods         level_1
#>           <char>          <char>
#> 1:       PRE2DUP    systemic MHT
#> 2: Duration rule reference level
#> 3:          None reference level
#>                                                                                            level_3b
#>                                                                                              <char>
#> 1: oestrogen alone; with C1, C2, C3, C4, C5, D1, D2, D3, E1, I1 or I2: oestrogen with a progestogen
#> 2:                                                  with A1, A2 or A6: oestrogen with a progestogen
#> 3:                                                                                  reference level
```
