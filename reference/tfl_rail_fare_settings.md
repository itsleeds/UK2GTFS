# Tube and DLR fare settings

Preset prices and rules for London Underground and Docklands Light
Railway fares, for use with
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md).
Every value can be changed.

## Usage

``` r
tfl_rail_fare_settings(
  zone_fares = tfl_zone_fares(),
  half_fare = 0.5,
  railcard = 2/3,
  child = TRUE,
  free = TRUE,
  peak_morning = c("06:30:00", "09:30:00"),
  peak_evening = c("16:00:00", "19:00:00"),
  evening_to_zone1_offpeak = TRUE,
  heathrow_always_peak = TRUE,
  interchange_metres = 350,
  heathrow_fares = tfl_heathrow_fares()
)
```

## Arguments

- zone_fares:

  data frame of prices, see
  [`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md).

- half_fare:

  numeric, the share of the adult fare paid with a 50% discount
  photocard, such as 16+ Zip Oyster, Jobcentre Plus Travel Discount or
  18-25 Care Leaver. Default 0.5. `NULL` leaves this category out.

- railcard:

  numeric, the share of the adult off-peak fare paid with a 16-25,
  26-30, Senior, HM Forces or Veterans Railcard loaded on an Oyster
  card, and of any adult fare paid with a Disabled Persons Railcard.
  Default 2/3, worked out to the penny; TfL's own rounding may differ
  slightly. `NULL` leaves these categories out.

- child, free:

  logical, whether Fares v2 includes children aged 11-15, who pay the
  child prices in `zone_fares`, and people who travel free, such as
  children aged 5-10. Default `TRUE`.

- peak_morning, peak_evening:

  character, the start and end of the peak on Mondays to Fridays that
  are not bank holidays, as `"HH:MM:SS"`. The start is included and the
  end is not.

- evening_to_zone1_offpeak:

  logical, whether a journey that starts outside Zone 1 in the evening
  peak and ends in Zone 1 is off-peak. Default `TRUE`, TfL's rule.

- heathrow_always_peak:

  logical, whether journeys between Heathrow and anywhere in or through
  Zone 1 are charged the peak fare at all times. Default `TRUE`, TfL's
  rule.

- interchange_metres:

  numeric, how far apart two stations can be for walking between them to
  count as changing trains, not as a new journey. Default 350. Fares v2
  only. See
  [`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md).

- heathrow_fares:

  data frame of Elizabeth line prices to and from Heathrow, see
  [`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md).

## Value

a list of class `tfl_rail_fare_settings`

## Details

Daily and weekly caps and Travelcards are not settings, because GTFS
cannot express them.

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
[`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md),
[`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md),
[`tfl_station_pairs`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md),
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
tfl_rail_fare_settings()
#> $zone_fares
#>    inner_zone outer_zone adult_peak adult_offpeak child_peak child_offpeak
#> 1           0          0        0.0           0.0       0.00          0.00
#> 2           1          1        3.1           3.0       1.05          0.95
#> 3           1          2        3.6           3.1       1.05          0.95
#> 4           1          3        3.9           3.3       1.05          0.95
#> 5           1          4        4.8           3.6       1.05          0.95
#> 6           1          5        5.3           3.8       1.05          0.95
#> 7           1          6        5.9           4.0       1.05          0.95
#> 8           1          7        7.1           5.2       1.45          1.45
#> 9           1          8        8.7           5.2       2.00          1.45
#> 10          1          9        8.8           5.3       2.00          1.45
#> 11          2          2        2.3           2.2       1.05          0.95
#> 12          2          3        2.5           2.3       1.05          0.95
#> 13          2          4        3.2           2.4       1.05          0.95
#> 14          2          5        3.4           2.5       1.05          0.95
#> 15          2          6        3.8           2.6       1.05          0.95
#> 16          2          7        5.2           3.7       1.05          0.95
#> 17          2          8        5.9           3.8       1.45          1.45
#> 18          2          9        5.9           3.8       1.45          1.45
#> 19          3          3        2.3           2.2       1.05          0.95
#> 20          3          4        2.5           2.3       1.05          0.95
#> 21          3          5        3.2           2.4       1.05          0.95
#> 22          3          6        3.4           2.5       1.05          0.95
#> 23          3          7        4.2           2.5       1.05          0.95
#> 24          3          8        5.1           2.5       1.05          0.95
#> 25          3          9        5.3           2.5       1.05          0.95
#> 26          4          4        2.3           2.2       1.05          0.95
#> 27          4          5        2.5           2.3       1.05          0.95
#> 28          4          6        3.2           2.4       1.05          0.95
#> 29          4          7        3.4           2.4       1.05          0.95
#> 30          4          8        4.2           2.4       1.05          0.95
#> 31          4          9        4.3           2.4       1.05          0.95
#> 32          5          5        2.3           2.2       1.05          0.95
#> 33          5          6        2.5           2.3       1.05          0.95
#> 34          5          7        3.1           2.4       1.05          0.95
#> 35          5          8        3.4           2.4       1.05          0.95
#> 36          5          9        3.7           2.4       1.05          0.95
#> 37          6          6        2.3           2.2       1.05          0.95
#> 38          6          7        2.3           2.1       1.05          0.95
#> 39          6          8        3.1           2.3       1.05          0.95
#> 40          6          9        3.2           2.4       1.05          0.95
#> 41          7          7        2.1           2.0       1.05          0.95
#> 42          7          8        2.3           2.1       1.05          0.95
#> 43          7          9        2.4           2.2       1.05          0.95
#> 44          8          8        2.1           2.0       1.05          0.95
#> 45          8          9        2.3           2.1       1.05          0.95
#> 46          9          9        2.1           2.0       1.05          0.95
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
# a longer morning peak
tfl_rail_fare_settings(peak_morning = c("06:30:00", "10:00:00"))
#> $zone_fares
#>    inner_zone outer_zone adult_peak adult_offpeak child_peak child_offpeak
#> 1           0          0        0.0           0.0       0.00          0.00
#> 2           1          1        3.1           3.0       1.05          0.95
#> 3           1          2        3.6           3.1       1.05          0.95
#> 4           1          3        3.9           3.3       1.05          0.95
#> 5           1          4        4.8           3.6       1.05          0.95
#> 6           1          5        5.3           3.8       1.05          0.95
#> 7           1          6        5.9           4.0       1.05          0.95
#> 8           1          7        7.1           5.2       1.45          1.45
#> 9           1          8        8.7           5.2       2.00          1.45
#> 10          1          9        8.8           5.3       2.00          1.45
#> 11          2          2        2.3           2.2       1.05          0.95
#> 12          2          3        2.5           2.3       1.05          0.95
#> 13          2          4        3.2           2.4       1.05          0.95
#> 14          2          5        3.4           2.5       1.05          0.95
#> 15          2          6        3.8           2.6       1.05          0.95
#> 16          2          7        5.2           3.7       1.05          0.95
#> 17          2          8        5.9           3.8       1.45          1.45
#> 18          2          9        5.9           3.8       1.45          1.45
#> 19          3          3        2.3           2.2       1.05          0.95
#> 20          3          4        2.5           2.3       1.05          0.95
#> 21          3          5        3.2           2.4       1.05          0.95
#> 22          3          6        3.4           2.5       1.05          0.95
#> 23          3          7        4.2           2.5       1.05          0.95
#> 24          3          8        5.1           2.5       1.05          0.95
#> 25          3          9        5.3           2.5       1.05          0.95
#> 26          4          4        2.3           2.2       1.05          0.95
#> 27          4          5        2.5           2.3       1.05          0.95
#> 28          4          6        3.2           2.4       1.05          0.95
#> 29          4          7        3.4           2.4       1.05          0.95
#> 30          4          8        4.2           2.4       1.05          0.95
#> 31          4          9        4.3           2.4       1.05          0.95
#> 32          5          5        2.3           2.2       1.05          0.95
#> 33          5          6        2.5           2.3       1.05          0.95
#> 34          5          7        3.1           2.4       1.05          0.95
#> 35          5          8        3.4           2.4       1.05          0.95
#> 36          5          9        3.7           2.4       1.05          0.95
#> 37          6          6        2.3           2.2       1.05          0.95
#> 38          6          7        2.3           2.1       1.05          0.95
#> 39          6          8        3.1           2.3       1.05          0.95
#> 40          6          9        3.2           2.4       1.05          0.95
#> 41          7          7        2.1           2.0       1.05          0.95
#> 42          7          8        2.3           2.1       1.05          0.95
#> 43          7          9        2.4           2.2       1.05          0.95
#> 44          8          8        2.1           2.0       1.05          0.95
#> 45          8          9        2.3           2.1       1.05          0.95
#> 46          9          9        2.1           2.0       1.05          0.95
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
#> [1] "06:30:00" "10:00:00"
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
