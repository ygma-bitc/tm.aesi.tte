# Create synthetic ADSL / ADAE / ADAETTE fixtures

Builds small in-memory ADaM-style datasets suitable for demos and unit
tests. No real patient data are used.

## Usage

``` r
make_synthetic_aesi_data(seed = 1L, variable_set = c("standard", "custom"))
```

## Arguments

- seed:

  Optional integer seed for reproducible demographics sampling.

- variable_set:

  (`character(1)`) `"standard"` (default) or `"custom"`; see Details.

## Value

A named list with `ADSL`, `ADAE`, and `ADAETTE`.

## Details

The `variable_set` argument controls which ADAE variables describe the
event outcome, treatment and duration:

- `"standard"`:

  CDISC-style `AEOUT` (e.g. `"RECOVERED/RESOLVED"`), `AECONTRT` (`"Y"` /
  `"N"`) and day-based `ADURN`.

- `"custom"`:

  Custom derived variables `AE_OUTCOME` (display labels),
  `AE_OUTCOME_DETAIL` (treatment detail), `AE_TRT_FL` (`"Yes"` / `"No"`)
  and month-based `AEDUR_MON`.

The fixtures contain two treatment arms (`"Dose A"`, `"Dose B"`; six
participants each) so that the T3 comparison (hazard ratio, log-rank
test) can be demonstrated and tested:

- `AESI05` and `AESI02`: one event and several censored records in each
  arm (estimable comparison).

- `AESI01`: events in `"Dose A"` only, i.e. the zero-event arm case in
  which the hazard ratio is `NE` (not estimable).

## Examples

``` r
data <- make_synthetic_aesi_data()
names(data$ADAE)
#>  [1] "STUDYID"  "USUBJID"  "ASEQ"     "AEDECOD"  "ASTDT"    "AENDT"   
#>  [7] "SAFFL"    "TRTEMFL"  "AEOUT"    "AECONTRT" "ADURN"    "TRT01A"  
#> [13] "AESEQ"    "AESI01FL" "AESI02FL" "AESI03FL" "AESI04FL" "AESI05FL"
#> [19] "AESI06FL" "AESI07FL" "AESI08FL"

# Custom outcome / treatment variables
custom <- make_synthetic_aesi_data(variable_set = "custom")
c("AE_OUTCOME", "AE_OUTCOME_DETAIL", "AE_TRT_FL") %in% names(custom$ADAE)
#> [1] TRUE TRUE TRUE
```
