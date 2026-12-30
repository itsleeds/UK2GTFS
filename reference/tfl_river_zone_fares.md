# River bus fares by zone

The preset adult prices of Uber Boat by Thames Clippers, used by
[`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md).
Edit the table and pass it back to change them.

## Usage

``` r
tfl_river_zone_fares()
```

## Value

a data frame with one row for each choice of `zones` and the prices in
GBP: `payg_peak` and `payg_offpeak` with Oyster or contactless, `online`
for a ticket from the website or app, and `ticket` for one bought at the
pier.

## Details

Read on 25 December 2026 from
<https://www.thamesclippers.com/plan-your-journey/ticket-information>,
which does not say when they came in. The package does not check for
later changes. The operator's page for commuters gives GBP 12.50, not
12.20, for an online ticket in two zones including Central.

The operator gives no price for a Cross River ticket bought at a pier,
so the price of the East zone ticket, which covers the same piers, is
used.

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md),
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md),
[`tfl_bus_routes`](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md),
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md),
[`tfl_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_settings.md),
[`tfl_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_types.md),
[`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md),
[`tfl_operators()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_operators.md),
[`tfl_piers()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_piers.md),
[`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md),
[`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md),
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
tfl_river_zone_fares()
#>            zones payg_peak payg_offpeak online ticket
#> 1           East       6.7          6.2    6.5    8.5
#> 2           West       6.7          6.2    6.5    8.5
#> 3        Central      10.8          9.9   10.6   14.8
#> 4 Central & East      12.4         11.4   12.2   16.0
#> 5 Central & West      12.4         11.4   12.2   16.0
#> 6            All      22.9         19.3   20.5   23.5
#> 7    Cross River       4.1          4.1    4.1    8.5
```
