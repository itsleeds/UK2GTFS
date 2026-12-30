# Operators of Transport for London buses and trams

The operators whose routes
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md)
considers for the TfL bus and tram fare. Edit the table and pass it back
to change them.

## Usage

``` r
tfl_operators()
```

## Value

a data frame of `code`, `operator` and `routes`

## Details

TfL's buses are run by contractors, so no single operator code marks a
TfL service. `code` is the operator's National Operator Code, or the
short code in TfL's own TransXChange files, which is what the TNDS
London file holds and
[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
keeps as the `agency_id`. TfL's files only cover an operator's TfL work,
so an operator can be `"all"` under its short code and `"listed"` under
its National Operator Code. `routes` says which of an operator's routes
count:

- `"all"`: the operator's London business is TfL work, so every tram
  route it runs is included, and every bus route with a stop in Greater
  London.

- `"listed"`: the operator also runs its own buses at its own fares.
  Only routes numbered in
  [tfl_bus_routes](https://itsleeds.github.io/UK2GTFS/reference/tfl_bus_routes.md),
  with enough of their stops in Greater London, are included.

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
[`tfl_piers()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_piers.md),
[`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md),
[`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md),
[`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md),
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
tfl_operators()
#>    code                             operator routes
#> 1  ABLO              Transport UK London Bus    all
#> 2  ALNO                  Arriva London North    all
#> 3  ALSO                  Arriva London South    all
#> 4  ARVA                  Arriva London North    all
#> 5  AVLO                        Arriva London    all
#> 6  DLBU                      Docklands Buses    all
#> 7  ELBG                    Stagecoach London    all
#> 8  GAHL                      Go-Ahead London    all
#> 9  LIBC          Lea Interchange Bus Company    all
#> 10 LOTR                       London Transit    all
#> 11 LSOV                     London Sovereign    all
#> 12 LUTD                        London United    all
#> 13 MTLN                            Metroline    all
#> 14 QULN                         Quality Line    all
#> 15 TRAM                         London Trams    all
#> 16 FALC                       Falcon Coaches listed
#> 17 GOCH                        Go-Coach Hire listed
#> 18 METR                             Metrobus listed
#> 19 SULV                       Sullivan Buses listed
#> 20 UNIB                                  Uno listed
#> 21   BE                        Blue Triangle    all
#> 22   CC                   First Capital East    all
#> 23   CX              Transport UK London Bus    all
#> 24   DC                      Docklands Buses    all
#> 25   EB                         Quality Line    all
#> 26   FB                       Falcon Coaches    all
#> 27   IF      East London Bus & Coach Company    all
#> 28   LC                       London Central    all
#> 29   LG                       London General    all
#> 30   LI          Lea Interchange Bus Company    all
#> 31   LO                       London Transit    all
#> 32   LU                        London United    all
#> 33   ME                             Metrobus    all
#> 34   ML                     Metroline Travel    all
#> 35   MN                  Arriva London North    all
#> 36   MT                       Metroline West    all
#> 37   SK South East London & Kent Bus Company    all
#> 38   SL                  Arriva London South    all
#> 39   SN                       Sullivan Buses    all
#> 40   SV                     London Sovereign    all
#> 41  TCL                         London Trams    all
#> 42   TE              Transport UK London Bus    all
#> 43   UN                                  Uno    all
```
