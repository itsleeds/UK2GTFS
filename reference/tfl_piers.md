# River bus piers and their zones

The piers
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md)
knows. Edit the table and pass it back to add or move one.

## Usage

``` r
tfl_piers()
```

## Value

a data frame of `pier_id` (the first seven characters of the pier's ATCO
codes in the TNDS London file), `pier_name` and `zone`: `"West"`,
`"Central"`, `"East"` or, for Canary Wharf, `"Central or East"`.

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
[`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md),
[`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md),
[`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md),
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
tfl_piers()
#>    pier_id                    pier_name            zone
#> 1  9300PUT                       Putney            West
#> 2  9300WRQ Wandsworth Riverside Quarter            West
#> 3  9300PLW         St Mary's Wandsworth            West
#> 4  9300CHP              Chelsea Harbour            West
#> 5  9300BSE                      Cadogan            West
#> 6  9300BSP      Battersea Power Station         Central
#> 7  9300SGW   Vauxhall (St George Wharf)         Central
#> 8  9300MBK                     Millbank         Central
#> 9  9300WMP        London Eye (Waterloo)         Central
#> 10 9300WMR                  Westminster         Central
#> 11 9300EMB                   Embankment         Central
#> 12 9300BFR                  Blackfriars         Central
#> 13 9300SWK                     Bankside         Central
#> 14 9300LBR           London Bridge City         Central
#> 15 9300TMP                        Tower         Central
#> 16 9300CAW                 Canary Wharf Central or East
#> 17 9300NEL                  Rotherhithe            East
#> 18 9300GLP     Greenland (Surrey Quays)            East
#> 19 9300MHT            Masthouse Terrace            East
#> 20 9300GNW                    Greenwich            East
#> 21 9300MIL              North Greenwich            East
#> 22 9300WRF                  Royal Wharf            East
#> 23 9300WAS     Woolwich (Royal Arsenal)            East
#> 24 9300BRV            Barking Riverside            East
```
