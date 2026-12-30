# River bus, cable car and Woolwich Ferry fare settings

Preset prices and rules for use with
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md).
Every value can be changed.

## Usage

``` r
tfl_river_fare_settings(
  zone_fares = tfl_river_zone_fares(),
  child = 0.5,
  cable_car = 7,
  cable_car_child = 3.5,
  woolwich_ferry = 0,
  offpeak = c("06:35:00", "09:27:00"),
  cross_river = list(c("9300NEL", "9300CAW"), c("9300GLP", "9300CAW"), c("9300BRV",
    "9300WAS"))
)
```

## Arguments

- zone_fares:

  data frame of river bus prices, see
  [`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md).

- child:

  numeric, the share of the adult river bus fare paid by children aged
  5-15. Default 0.5. It does not apply to Cross River tickets.

- cable_car, cable_car_child:

  numeric, the one-way fare in GBP on the IFS Cloud Cable Car for adults
  and for children aged 5-15. Defaults 7.00 and 3.50, from Mayoral
  Decision 3464 (March 2026).

- woolwich_ferry:

  numeric, the fare on the Woolwich Ferry. Default 0.

- offpeak:

  character, the start and end of the river buses' off-peak time on
  Mondays to Fridays that are not bank holidays, as `"HH:MM:SS"`. It is
  the opposite of the Tube's: the morning rush is cheaper, and every
  other time, weekends included, is peak.

- cross_river:

  a list of pairs of `pier_id`s between which the cheaper Cross River
  fare is charged.

## Value

a list of class `tfl_river_fare_settings`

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
[`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md),
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
tfl_river_fare_settings()
#> $zone_fares
#>            zones payg_peak payg_offpeak online ticket
#> 1           East       6.7          6.2    6.5    8.5
#> 2           West       6.7          6.2    6.5    8.5
#> 3        Central      10.8          9.9   10.6   14.8
#> 4 Central & East      12.4         11.4   12.2   16.0
#> 5 Central & West      12.4         11.4   12.2   16.0
#> 6            All      22.9         19.3   20.5   23.5
#> 7    Cross River       4.1          4.1    4.1    8.5
#> 
#> $child
#> [1] 0.5
#> 
#> $cable_car
#> [1] 7
#> 
#> $cable_car_child
#> [1] 3.5
#> 
#> $woolwich_ferry
#> [1] 0
#> 
#> $offpeak
#> [1] "06:35:00" "09:27:00"
#> 
#> $cross_river
#> $cross_river[[1]]
#> [1] "9300NEL" "9300CAW"
#> 
#> $cross_river[[2]]
#> [1] "9300GLP" "9300CAW"
#> 
#> $cross_river[[3]]
#> [1] "9300BRV" "9300WAS"
#> 
#> 
#> attr(,"class")
#> [1] "tfl_river_fare_settings"
# a cheaper cable car
tfl_river_fare_settings(cable_car = 5, cable_car_child = 2.5)
#> $zone_fares
#>            zones payg_peak payg_offpeak online ticket
#> 1           East       6.7          6.2    6.5    8.5
#> 2           West       6.7          6.2    6.5    8.5
#> 3        Central      10.8          9.9   10.6   14.8
#> 4 Central & East      12.4         11.4   12.2   16.0
#> 5 Central & West      12.4         11.4   12.2   16.0
#> 6            All      22.9         19.3   20.5   23.5
#> 7    Cross River       4.1          4.1    4.1    8.5
#> 
#> $child
#> [1] 0.5
#> 
#> $cable_car
#> [1] 5
#> 
#> $cable_car_child
#> [1] 2.5
#> 
#> $woolwich_ferry
#> [1] 0
#> 
#> $offpeak
#> [1] "06:35:00" "09:27:00"
#> 
#> $cross_river
#> $cross_river[[1]]
#> [1] "9300NEL" "9300CAW"
#> 
#> $cross_river[[2]]
#> [1] "9300GLP" "9300CAW"
#> 
#> $cross_river[[3]]
#> [1] "9300BRV" "9300WAS"
#> 
#> 
#> attr(,"class")
#> [1] "tfl_river_fare_settings"
```
