# The fare types the TfL functions can use

TfL charges the same journey differently by passenger, time and way of
paying, and GTFS cannot hold all of that. This lists the choices to make
when adding the fares, like
[`netex_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fare_types.md)
does for bus operators' fares.

## Usage

``` r
tfl_fare_types()
```

## Value

a data frame of `function_name`, `argument`, `value`, whether it applies
to GTFS `v1` and `v2`, and what it `means`

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md),
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md),
[`tfl_bus_routes`](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md),
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md),
[`tfl_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_settings.md),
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
tfl_fare_types()
#>               function_name    argument             value   v1    v2
#> 1        gtfs_add_tfl_fares       rider             adult TRUE FALSE
#> 2        gtfs_add_tfl_fares       rider         half_fare TRUE FALSE
#> 3        gtfs_add_tfl_fares       rider              free TRUE FALSE
#> 4   gtfs_add_tfl_rail_fares     payment              payg TRUE  TRUE
#> 5   gtfs_add_tfl_rail_fares     payment            ticket TRUE  TRUE
#> 6   gtfs_add_tfl_rail_fares       rider             adult TRUE FALSE
#> 7   gtfs_add_tfl_rail_fares       rider             child TRUE FALSE
#> 8   gtfs_add_tfl_rail_fares       rider         half_fare TRUE FALSE
#> 9   gtfs_add_tfl_rail_fares       rider          railcard TRUE FALSE
#> 10  gtfs_add_tfl_rail_fares       rider disabled_railcard TRUE FALSE
#> 11  gtfs_add_tfl_rail_fares        time           offpeak TRUE FALSE
#> 12  gtfs_add_tfl_rail_fares        time              peak TRUE FALSE
#> 13  gtfs_add_tfl_rail_fares travel_date            a date TRUE  TRUE
#> 14 gtfs_add_tfl_river_fares     payment              payg TRUE  TRUE
#> 15 gtfs_add_tfl_river_fares     payment            online TRUE  TRUE
#> 16 gtfs_add_tfl_river_fares     payment            ticket TRUE  TRUE
#> 17 gtfs_add_tfl_river_fares       rider             adult TRUE FALSE
#> 18 gtfs_add_tfl_river_fares       rider             child TRUE FALSE
#> 19 gtfs_add_tfl_river_fares        time           offpeak TRUE FALSE
#> 20 gtfs_add_tfl_river_fares        time              peak TRUE FALSE
#> 21 gtfs_add_tfl_river_fares travel_date            a date TRUE  TRUE
#>                                                   means
#> 1                                   Adult pay as you go
#> 2                               50% discount photocards
#> 3             Free travel, including children aged 5-15
#> 4                   Oyster or contactless pay as you go
#> 5                                   Paper single ticket
#> 6                                                 Adult
#> 7                            11-15 Zip Oyster photocard
#> 8                               50% discount photocards
#> 9  16-25, 26-30, Senior, HM Forces or Veterans Railcard
#> 10                            Disabled Persons Railcard
#> 11                                             Off-peak
#> 12                                                 Peak
#> 13      With travel_time, only the fares at that moment
#> 14                  Oyster or contactless pay as you go
#> 15                       Ticket from the website or app
#> 16                            Ticket bought at the pier
#> 17                                                Adult
#> 18                                            Aged 5-15
#> 19                            Monday to Friday mornings
#> 20                                      All other times
#> 21      With travel_time, only the fares at that moment
```
