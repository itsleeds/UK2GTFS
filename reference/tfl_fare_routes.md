# Find the routes that charge the TfL bus and tram fare

London's timetable data mixes TfL buses with other services that do not
charge the TfL fare: coaches, buses crossing the boundary, the
Underground, the Docklands Light Railway, river buses and rail
replacement buses. This reports, for every route, whether
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md)
would price it and why.

## Usage

``` r
tfl_fare_routes(
  gtfs,
  operators = tfl_operators(),
  route_list = NULL,
  min_london_share = 0.45,
  include = NULL,
  exclude = NULL
)
```

## Arguments

- gtfs:

  a GTFS object (named list), for example from
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md).

- operators:

  data frame, see
  [`tfl_operators()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_operators.md).

- route_list:

  character, TfL route numbers, used for operators marked `"listed"`.
  Default
  [tfl_bus_routes](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md).

- min_london_share:

  numeric from 0 to 1, see Details. Default 0.45.

- include, exclude:

  character, optional `route_id`s to price, or not to price, whatever
  the rules say.

## Value

a data.table with one row per route: `route_id`, `route_short_name`,
`route_type`, `operator`, `london_share`, `tfl_fare` (logical) and
`reason`. `london_share` is only calculated for buses of the operators
in `operators`.

## Details

A route is priced when it is a bus or tram, its operator is in
`operators` and it serves London. For operators marked `"all"`, one stop
in Greater London is enough for a bus, and trams are not checked because
their stops carry national codes. For operators marked `"listed"`, the
route's number must be in `route_list` and at least `min_london_share`
of its stops must be in Greater London (their ATCO code starts with
490). The share matters because numbers are reused: Metrobus and TfL run
different routes called 411. Rail replacement buses, numbered like
`DL-3`, are left out.

The operator is read from `agency_noc` where the feed has one, as the
Bus Open Data Service's GTFS does, and otherwise from `agency_id`, which
is where
[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
puts it.

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md),
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md),
[`tfl_bus_routes`](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md),
[`tfl_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_settings.md),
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
