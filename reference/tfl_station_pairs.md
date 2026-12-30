# Zones charged between each pair of stations

The lowest and highest fare zone that Transport for London charges for,
for every pair of London Underground, Docklands Light Railway, London
Overground and Elizabeth line stations. Used by
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md).
Edit it and pass it as `pairs` to correct a fare.

## Usage

``` r
tfl_station_pairs
```

## Format

A data frame with 103,740 rows and 4 columns:

- station_a,station_b:

  codes from
  [tfl_station_zones](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md).
  Each pair is listed once and applies in both directions.

- inner_zone,outer_zone:

  lowest and highest zone charged for. Both are 0 for the free journeys
  between Heathrow and Hatton Cross stations.

## Details

TfL does not publish this table. It was worked out on 25 December 2026
from the October 2026 TNDS timetable and the National Rail timetable.
The question it answers is mostly whether TfL expects a journey to go
through Zone 1, which costs more. That is hard to tell where going
through Zone 1 takes about as long as going round it. So about 2,700
pairs, mostly of that kind, were looked up in TfL's single fare finder,
and similar pairs nearby were given the same answer.

The prices this gives were compared with the fare finder for pairs
picked at random, before correcting those pairs as well:

- Tube and DLR stations, neither in Zone 1: 142 of 144 agreed (99%).

- Pairs with an Overground or Elizabeth line station, not counting the
  Elizabeth line at Heathrow: 162 of 191 agreed (85%). The average
  error, counting the right ones as zero, was 21p in the peak. In 11 of
  the 29 that were wrong TfL charges its higher National Rail prices,
  which this table cannot hold. That is most common at the stations
  between Clapham High Street and Queens Road Peckham.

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
[`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)
