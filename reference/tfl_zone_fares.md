# Tube and DLR pay as you go fares by zone

The preset prices used by
[`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md).
Edit the table and pass it back to change them.

## Usage

``` r
tfl_zone_fares()
```

## Value

a data frame with one row for each range of zones: `inner_zone` and
`outer_zone`, the lowest and highest zone travelled in, and the prices
in GBP `adult_peak`, `adult_offpeak`, `child_peak`, `child_offpeak`, and
for paper tickets `adult_ticket` and `child_ticket`. The row for zone 0
is free travel between the Heathrow stations.

## Details

The adult fares are from Mayoral Decision 3464 (March 2026), with the
three off-peak fares corrected from 5 July 2026 by Mayoral Decision
3517. They were read on 25 December 2026 and agree with
<https://tfl.gov.uk/how-to-pay/check-travel-costs/tube-and-rail-fares>.
The package does not check for later changes. The child fares are the
Zip Oyster 11-15 fares, and the ticket prices the adult and child cash
single fares, from the same decision.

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
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md)

## Examples

``` r
fares <- tfl_zone_fares()
# a 5% rise in adult fares, to the nearest 10p
fares$adult_peak <- round(fares$adult_peak * 1.05, 1)
fares$adult_offpeak <- round(fares$adult_offpeak * 1.05, 1)
tfl_rail_fare_settings(zone_fares = fares)
#> $zone_fares
#>    inner_zone outer_zone adult_peak adult_offpeak child_peak child_offpeak
#> 1           0          0        0.0           0.0       0.00          0.00
#> 2           1          1        3.3           3.2       1.05          0.95
#> 3           1          2        3.8           3.3       1.05          0.95
#> 4           1          3        4.1           3.5       1.05          0.95
#> 5           1          4        5.0           3.8       1.05          0.95
#> 6           1          5        5.6           4.0       1.05          0.95
#> 7           1          6        6.2           4.2       1.05          0.95
#> 8           1          7        7.5           5.5       1.45          1.45
#> 9           1          8        9.1           5.5       2.00          1.45
#> 10          1          9        9.2           5.6       2.00          1.45
#> 11          2          2        2.4           2.3       1.05          0.95
#> 12          2          3        2.6           2.4       1.05          0.95
#> 13          2          4        3.4           2.5       1.05          0.95
#> 14          2          5        3.6           2.6       1.05          0.95
#> 15          2          6        4.0           2.7       1.05          0.95
#> 16          2          7        5.5           3.9       1.05          0.95
#> 17          2          8        6.2           4.0       1.45          1.45
#> 18          2          9        6.2           4.0       1.45          1.45
#> 19          3          3        2.4           2.3       1.05          0.95
#> 20          3          4        2.6           2.4       1.05          0.95
#> 21          3          5        3.4           2.5       1.05          0.95
#> 22          3          6        3.6           2.6       1.05          0.95
#> 23          3          7        4.4           2.6       1.05          0.95
#> 24          3          8        5.4           2.6       1.05          0.95
#> 25          3          9        5.6           2.6       1.05          0.95
#> 26          4          4        2.4           2.3       1.05          0.95
#> 27          4          5        2.6           2.4       1.05          0.95
#> 28          4          6        3.4           2.5       1.05          0.95
#> 29          4          7        3.6           2.5       1.05          0.95
#> 30          4          8        4.4           2.5       1.05          0.95
#> 31          4          9        4.5           2.5       1.05          0.95
#> 32          5          5        2.4           2.3       1.05          0.95
#> 33          5          6        2.6           2.4       1.05          0.95
#> 34          5          7        3.3           2.5       1.05          0.95
#> 35          5          8        3.6           2.5       1.05          0.95
#> 36          5          9        3.9           2.5       1.05          0.95
#> 37          6          6        2.4           2.3       1.05          0.95
#> 38          6          7        2.4           2.2       1.05          0.95
#> 39          6          8        3.3           2.4       1.05          0.95
#> 40          6          9        3.4           2.5       1.05          0.95
#> 41          7          7        2.2           2.1       1.05          0.95
#> 42          7          8        2.4           2.2       1.05          0.95
#> 43          7          9        2.5           2.3       1.05          0.95
#> 44          8          8        2.2           2.1       1.05          0.95
#> 45          8          9        2.4           2.2       1.05          0.95
#> 46          9          9        2.2           2.1       1.05          0.95
#>    adult_ticket child_ticket
#> 1           0.0          0.0
#> 2           7.0          3.5
#> 3           7.0          3.5
#> 4           7.0          3.5
#> 5           7.0          3.5
#> 6           7.0          3.5
#> 7           7.0          3.5
#> 8           8.7          4.3
#> 9           9.9          4.9
#> 10         10.3          5.1
#> 11          7.0          3.5
#> 12          7.0          3.5
#> 13          7.0          3.5
#> 14          7.0          3.5
#> 15          7.0          3.5
#> 16          7.0          3.5
#> 17          8.6          4.3
#> 18          8.6          4.3
#> 19          7.0          3.5
#> 20          7.0          3.5
#> 21          7.0          3.5
#> 22          7.0          3.5
#> 23          7.0          3.5
#> 24          7.0          3.5
#> 25          7.0          3.5
#> 26          7.0          3.5
#> 27          7.0          3.5
#> 28          7.0          3.5
#> 29          7.0          3.5
#> 30          7.0          3.5
#> 31          7.0          3.5
#> 32          7.0          3.5
#> 33          7.0          3.5
#> 34          7.0          3.5
#> 35          7.0          3.5
#> 36          7.0          3.5
#> 37          7.0          3.5
#> 38          7.0          3.5
#> 39          7.0          3.5
#> 40          7.0          3.5
#> 41          7.0          3.5
#> 42          7.0          3.5
#> 43          7.0          3.5
#> 44          7.0          3.5
#> 45          7.0          3.5
#> 46          7.0          3.5
#> 
#> $half_fare
#> [1] 0.5
#> 
#> $railcard
#> [1] 0.6666667
#> 
#> $child
#> [1] TRUE
#> 
#> $free
#> [1] TRUE
#> 
#> $peak_morning
#> [1] "06:30:00" "09:30:00"
#> 
#> $peak_evening
#> [1] "16:00:00" "19:00:00"
#> 
#> $evening_to_zone1_offpeak
#> [1] TRUE
#> 
#> $heathrow_always_peak
#> [1] TRUE
#> 
#> $interchange_metres
#> [1] 350
#> 
#> $heathrow_fares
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
#> 
#> attr(,"class")
#> [1] "tfl_rail_fare_settings"
```
