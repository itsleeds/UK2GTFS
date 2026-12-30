# Fare zones of Tube, DLR, Overground and Elizabeth line stations

The Transport for London fare zones of every London Underground and
Docklands Light Railway station, taken from the TfL Unified API
(<https://api.tfl.gov.uk/StopPoint/Mode/tube,dlr>) on 25 December 2026,
and the same for the London Overground and Elizabeth line stations that
are in a numbered zone. Used by
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md).
Powered by TfL Open Data.

## Usage

``` r
tfl_station_zones
```

## Format

A data frame with 456 rows and 5 columns:

- station_id:

  NaPTAN code of the station, e.g. `940GZZLUKSX`. The Tube, DLR and
  National Rail parts of a station have separate codes, and the National
  Rail ones start with `910G`.

- station_name:

  name in the TNDS or National Rail timetable

- zone:

  fare zone, e.g. `2`, or `2/3` for a station on the boundary, which
  counts as whichever zone makes the journey cheaper

- zone_min,zone_max:

  the lowest and highest zone the station is in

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
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)
