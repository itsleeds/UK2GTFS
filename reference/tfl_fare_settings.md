# Transport for London bus and tram fare settings

Preset prices and Hopper fare rules for TfL buses and trams, for use
with
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md).
Every value can be changed.

## Usage

``` r
tfl_fare_settings(
  adult = 1.85,
  half_fare = 0.9,
  free = 0,
  hopper_minutes = 60,
  hopper_transfers = Inf,
  hopper_measure = c("boarding", "arrival")
)
```

## Arguments

- adult:

  numeric, adult pay as you go single fare in GBP. Default 1.85.

- half_fare:

  numeric, the 50% discounted single fare in GBP, paid by holders of
  several photocards including Jobcentre Plus Travel Discount and 18-25
  Care Leaver. Default 0.90. `NULL` leaves this category out.

- free:

  numeric, the fare in GBP for people who travel free, such as children
  aged 5-10 and holders of an 11-15 Zip Oyster photocard. Default 0.
  `NULL` leaves this category out.

- hopper_minutes:

  numeric, how long the Hopper fare lasts, in minutes. Default 60.
  `NULL` turns the Hopper fare off, so every bus or tram boarded is
  charged.

- hopper_transfers:

  numeric, how many free changes the Hopper fare allows. Default `Inf`,
  TfL's rule. GTFS v1 can only express 0, 1, 2 or unlimited.

- hopper_measure:

  character, what has to happen before the Hopper time runs out.
  `"boarding"` (default) is TfL's rule: the last vehicle must be boarded
  in time. `"arrival"` is a stricter rule: the last vehicle must also
  arrive in time. GTFS Fares v2 only.

## Value

a list of class `tfl_fare_settings`

## Details

The presets are the pay as you go fares from 1 November 2026, as
published at
<https://tfl.gov.uk/how-to-pay/check-travel-costs/bus-and-tram-fares>
and read on 25 December 2026. The package does not check for later
changes, so compare them with that page before relying on them.
Immediately before 1 November 2026 the adult fare was GBP 1.75.

The daily and weekly caps (GBP 5.55 and GBP 26.10 for adults) and the
Bus & Tram Pass season tickets are not settings, because neither version
of GTFS fares can express a cap on a day's or a week's spending.

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md),
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md),
[`tfl_bus_routes`](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md),
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md),
[`tfl_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_types.md),
[`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md),
[`tfl_operators()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_operators.md),
[`tfl_piers()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_piers.md),
[`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md),
[`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md),
[`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md),
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
tfl_fare_settings()
#> $adult
#> [1] 1.85
#> 
#> $half_fare
#> [1] 0.9
#> 
#> $free
#> [1] 0
#> 
#> $hopper_minutes
#> [1] 60
#> 
#> $hopper_transfers
#> [1] Inf
#> 
#> $hopper_measure
#> [1] "boarding"
#> 
#> attr(,"class")
#> [1] "tfl_fare_settings"
# test a price rise
tfl_fare_settings(adult = 1.95, half_fare = 0.95)
#> $adult
#> [1] 1.95
#> 
#> $half_fare
#> [1] 0.95
#> 
#> $free
#> [1] 0
#> 
#> $hopper_minutes
#> [1] 60
#> 
#> $hopper_transfers
#> [1] Inf
#> 
#> $hopper_measure
#> [1] "boarding"
#> 
#> attr(,"class")
#> [1] "tfl_fare_settings"
# allow 10 minutes for buses running late
tfl_fare_settings(hopper_minutes = 50)
#> $adult
#> [1] 1.85
#> 
#> $half_fare
#> [1] 0.9
#> 
#> $free
#> [1] 0
#> 
#> $hopper_minutes
#> [1] 50
#> 
#> $hopper_transfers
#> [1] Inf
#> 
#> $hopper_measure
#> [1] "boarding"
#> 
#> attr(,"class")
#> [1] "tfl_fare_settings"
# no Hopper fare
tfl_fare_settings(hopper_minutes = NULL)
#> $adult
#> [1] 1.85
#> 
#> $half_fare
#> [1] 0.9
#> 
#> $free
#> [1] 0
#> 
#> $hopper_minutes
#> NULL
#> 
#> $hopper_transfers
#> [1] Inf
#> 
#> $hopper_measure
#> [1] "boarding"
#> 
#> attr(,"class")
#> [1] "tfl_fare_settings"
```
