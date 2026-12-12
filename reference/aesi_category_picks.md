# Category selector for [`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md)

Builds a
[`teal.picks::picks()`](https://rdrr.io/pkg/teal.picks/man/picks.html)
object that fixes the time-to-event dataset and restricts the column to
`paramcd_var`, while letting the user choose one parameter code.

## Usage

``` r
aesi_category_picks(
  dataname = "ADAETTE",
  paramcd_var = "PARAMCD",
  choices = function(x) !is.na(x),
  selected = NULL
)
```

## Arguments

- dataname:

  (`character(1)`) Dataset name in `teal_data`. Must match `tte_name`
  passed to
  [`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md).

- paramcd_var:

  (`character(1)`) Parameter-code column. Must match `paramcd_var`
  passed to
  [`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md).

- choices:

  Parameter codes offered in the picker. A function is applied to the
  column by
  [`teal.picks::values()`](https://rdrr.io/pkg/teal.picks/man/picks.html);
  the default keeps non-missing values. A character vector lists the
  codes explicitly.

- selected:

  (`character(1)` or `NULL`) Initially selected parameter code. `NULL`
  selects the first available choice.

## Value

A `picks` object.

## Examples

``` r
aesi_category_picks(selected = "AESI01")
#>  <picks>
#>    <datasets>:
#>      choices: ADAETTE
#>      selected: ADAETTE
#>      multiple=FALSE, ordered=FALSE, fixed=TRUE
#>    <variables>:
#>      choices: PARAMCD
#>      selected: PARAMCD
#>      multiple=FALSE, ordered=FALSE, fixed=TRUE, allow-clear=FALSE
#>    <values>:
#>      choices: <fn>
#>      selected: AESI01
#>      multiple=FALSE, ordered=FALSE, fixed=FALSE
```
