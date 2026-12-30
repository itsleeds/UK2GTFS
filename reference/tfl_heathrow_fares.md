# Elizabeth line fares to and from Heathrow

These cost more than the Tube from Heathrow and do not follow the usual
zones. The preset prices used by
[`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md).

## Usage

``` r
tfl_heathrow_fares()
```

## Value

a data frame with one row for each kind of journey: `journey`, which is
`"paddington"` (between Heathrow and Paddington) or the lowest zone
travelled in, from `"zone1"` (any other journey to, from or through
Zone 1) to `"zone5"`, and the same price columns as
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md).

## Details

The pay as you go fares were read from TfL's single fare finder, and the
ticket prices from the National Rail fares feed, on 25 December 2026.
Child fares are assumed to be half the adult fare, and the ticket price
for Zone 2 to be the same as for Zone 3. A few journeys cost up to GBP
2.90 more than this: those through Zone 1 to stations in Zones 7 to 9
and to some in south London. Heathrow Express fares are not included.

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md),
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md),
[`tfl_bus_routes`](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md),
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md),
[`tfl_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_settings.md),
[`tfl_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_types.md),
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
tfl_heathrow_fares()
#>      journey adult_peak adult_offpeak adult_ticket child_peak child_offpeak
#> 1 paddington       14.6          14.6         14.7       7.30          7.30
#> 2      zone1       15.5          15.5         19.8       7.75          7.75
#> 3      zone2       10.3           9.1         10.4       5.15          4.55
#> 4      zone3        9.9           9.0         10.4       4.95          4.50
#> 5      zone4        9.7           8.9          9.6       4.85          4.45
#> 6      zone5        9.0           8.8          8.8       4.50          4.40
#>   child_ticket
#> 1         7.35
#> 2         9.90
#> 3         5.20
#> 4         5.20
#> 5         4.80
#> 6         4.40
```
