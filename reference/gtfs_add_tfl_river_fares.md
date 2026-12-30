# Add river bus, cable car and Woolwich Ferry fares to a GTFS object

Prices London's river buses, the IFS Cloud Cable Car and the Woolwich
Ferry, as original GTFS fares (v1), GTFS Fares v2 or both. Use it on the
output of
[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
for the London file (`L.zip`) of the Traveline National Dataset, with
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md)
and
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md).

## Usage

``` r
gtfs_add_tfl_river_fares(
  gtfs,
  fares_version = 1,
  fares = tfl_river_fare_settings(),
  rider = c("adult", "child"),
  time = c("offpeak", "peak"),
  payment = c("payg", "online", "ticket"),
  travel_date = NULL,
  travel_time = NULL,
  bank_holidays = get_bank_holidays(),
  piers = tfl_piers(),
  fare_agency = "TFL",
  silent = FALSE
)
```

## Arguments

- gtfs:

  a GTFS object (named list).

- fares_version:

  numeric, `1`, `2` or `c(1, 2)`, as in
  [`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md).
  Default `1`.

- fares:

  fare settings from
  [`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md).

- rider:

  character, whose fare to use in GTFS v1: `"adult"` (default) or
  `"child"`.

- time:

  character, which pay as you go river bus fare to use in GTFS v1:
  `"offpeak"` (default) or `"peak"`. Ignored if there is a
  `travel_date`. Most of the day is peak, see
  [`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md).

- payment:

  character, `"payg"` (default) for Oyster and contactless, `"online"`
  for a ticket from the website or app, or `"ticket"` for one bought at
  the pier. The cable car charges the same for each.

- travel_date, travel_time:

  optional date, and time as `"HH:MM"`, to give only the fares that
  apply then. Use both or neither.

- bank_holidays:

  dates that are off-peak all day, as a Date vector or a data frame from
  [`get_bank_holidays()`](https://itsleeds.github.io/UK2GTFS/reference/get_bank_holidays.md).
  The default downloads them. `NULL` treats bank holidays as ordinary
  days. Used in Fares v2 and with a `travel_date`.

- piers:

  data frame, see
  [`tfl_piers()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_piers.md).

- fare_agency:

  character, the `agency_id` that owns the GTFS v1 fares, as in
  [`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md).

- silent:

  logical, if `FALSE` (default) a message says what was priced.

## Value

the GTFS object with fare tables added

## Details

**What is priced**

Every route whose stops are all piers in `piers`, all cable car stations
or all Woolwich Ferry piers. Sightseeing boats are not in the TNDS
London file.

**Choosing a fare type**

`payment` chooses between pay as you go, tickets bought online and
tickets bought at the pier. Return, carnet and season tickets, the
hop-on hop-off ticket and advance purchase discounts are not modelled.

**Assumptions**

- *River buses charge by the zones passed through*, and changing boats
  is one journey.

- *Peak times are by the timetable*: the time the first boat leaves
  stands in for the time of touching in.

- *Discounts.* Children pay half and the 5-10 Zip photocard, which is
  free travel on buses and the Tube, is also half fare here. Discounts
  for holders of Travelcards, Freedom Passes and 60+ photocards are not
  modelled. Railcards and the 50% discount photocards give nothing off.

- *The daily cap does not cover these services*, so their fares are
  always paid in full.

GTFS v1 holds one price, chosen by `rider` and `time`, and needs
`stops.zone_id`, which is set to the pier.

Calling the function again replaces the fares it added before.

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md),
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
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
if (FALSE) { # \dontrun{
gtfs <- transxchange2gtfs("L.zip", ncores = 2)
gtfs <- gtfs_add_tfl_fares(gtfs, fares_version = 2)
gtfs <- gtfs_add_tfl_rail_fares(gtfs, fares_version = 2)
gtfs <- gtfs_add_tfl_river_fares(gtfs, fares_version = 2)
} # }
```
