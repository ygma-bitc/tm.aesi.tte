# Choose the reference arm

Priority: explicit `ref_arm` (if it is one of `arm_levels`), then an arm
named like a control ("Placebo", "Control", "Vehicle",
case-insensitive), then the first level.

## Usage

``` r
resolve_ref_arm(arm_levels, ref_arm = NULL)
```

## Arguments

- arm_levels:

  Character vector of arm levels that contain participants.

- ref_arm:

  `character(1)` requested reference arm or `NULL`.

## Value

A list with `ref_arm` (`character(1)` or `NA` when `arm_levels` is
empty) and `note` (`character(1)` or `NULL`; set when the request was
not honoured).
