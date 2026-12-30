# Describe the PRE2DUP exposures of add_lmed_v20261218()

Return the definitions of the requested weekly exposures. The
description uses the supplied settings and does not verify a study run.

## Usage

``` r
describe_lmed_v20261218(columns, pre2dup_categories)
```

## Arguments

- columns:

  Distinct PRE2DUP column names in the desired order. Use
  `approachpre2dup1` through `approachpre2dup6` or their `rd_` variants.
  Approach 3b has only `rd_` variants.

- pre2dup_categories:

  The category codes supplied to
  [`add_lmed_v20261218()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261218.md).
  At least one code MUST represent a product. D4 has no product. D3 and
  E1 MUST retain their fixed durations.

## Value

A list with the classifier name, package version and distinct category
codes in input order. The list also contains these elements.

- `variables` gives one row per column.

- `tables$categories` gives the products, periods and requested
  treatment levels.

- `figures$periods` is a grid grob for one fictional A1 history,
  independent of the selection.

- `methods_text` gives the methods paragraphs.

- `references` gives the citations and URLs in order of first use.

## See also

[`lmed_category_table_v20261218()`](https://skalkidou-lab.github.io/mht/reference/lmed_category_table_v20261218.md)
and
[`vignette("lmed-v20261218")`](https://skalkidou-lab.github.io/mht/articles/lmed-v20261218.md).

## Examples

``` r
x <- describe_lmed_v20261218("rd_approachpre2dup3b_single_prev3y", "A1")
x$variables
#>                              variable
#>                                <char>
#> 1: rd_approachpre2dup3b_single_prev3y
#>                                                                                       label
#>                                                                                      <char>
#> 1: Approach 3b (progestogen types combined), first episode only, former use after 156 weeks
#>                                                                    source
#>                                                                    <char>
#> 1: Swedish Prescribed Drug Register (LMED) and hospital stays for PRE2DUP
#>                                                                                                                                                                                           definition
#>                                                                                                                                                                                               <char>
#> 1: The category table gives the treatments of approach 3b. The reference is weeks before the first treatment, including weeks with local MHT alone. Conflicting prescriptions form a separate level.
#>                                                                                                                                                                              method
#>                                                                                                                                                                              <char>
#> 1: Weeks from a second episode onwards are marked for exclusion. Former use follows an episode of at least 156 weeks. Untreated weeks after a shorter one are marked for exclusion.
# Use a portrait page so the labels fit.
path <- tempfile(fileext = ".pdf")
grDevices::pdf(path, width = 7, height = 9.5)
grid::grid.draw(x$figures$periods)
invisible(grDevices::dev.off())
unlink(path)
```
