# Add Transport for London bus and tram fares to a GTFS object

Prices the TfL bus and tram routes in a GTFS object, including the
Hopper fare, as original GTFS fares (v1), GTFS Fares v2 or both. Use it
on the output of
[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
for the London file (`L.zip`) of the Traveline National Dataset.

## Usage

``` r
gtfs_add_tfl_fares(
  gtfs,
  fares_version = 1,
  fares = tfl_fare_settings(),
  rider = c("adult", "half_fare", "free"),
  fare_agency = "TFL",
  silent = FALSE,
  ...
)
```

## Arguments

- gtfs:

  a GTFS object (named list).

- fares_version:

  numeric, `1` for `fare_attributes` and `fare_rules`, `2` for GTFS
  Fares v2, or `c(1, 2)` for both. Default `1`.

- fares:

  fare settings from
  [`tfl_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_settings.md).

- rider:

  character, whose fare to use in GTFS v1: `"adult"` (default),
  `"half_fare"` or `"free"`.

- fare_agency:

  character, the `agency_id` that owns the GTFS v1 fare, added to
  `agency` if it is not there. Default `"TFL"`. See Details for `NA`.

- silent:

  logical, if `FALSE` (default) a message says how many routes were
  priced and how many were not.

- ...:

  passed to
  [`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md)
  to change which routes are priced.

## Value

the GTFS object with fare tables added. The table from
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md)
is attached as the attribute `"tfl_fare_routes"`.

## Details

**What is priced**

TfL buses and trams only. For the Underground and Docklands Light
Railway, use
[`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md)
as well, and for river buses, the cable car and the Woolwich Ferry use
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md).
Coaches and other operators' buses charge different fares and are left
without one, which GTFS defines as an unknown fare, not a free one. See
[`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md)
for how routes are chosen and how to change the choice.

**How the Hopper fare is modelled**

One fare buys unlimited bus and tram journeys within an hour of first
touching in. In GTFS v1 this is one fare with `transfers` and
`transfer_duration`. In Fares v2 it is a free transfer in
`fare_transfer_rules` with a `duration_limit`. These simplifications
apply:

- *Times are timetabled, not actual.* A journey planner decides whether
  a change is in time from the scheduled departures. Someone who touches
  in for a late bus may still be, or no longer be, within the hour.
  Changes close to the limit are the uncertain ones; try a shorter or
  longer `hopper_minutes` to see how much they matter.

- *The clock starts when the first vehicle leaves its stop*, standing in
  for touching in. In Fares v2 it stops when the last vehicle leaves, or
  when it arrives with `hopper_measure = "arrival"`. GTFS v1 does not
  define this, so it is up to the journey planner.

- *Going by Tube or train between two buses.* TfL still allows the
  Hopper fare. Fares v2 transfer rules only join consecutive legs, so
  the second bus is charged again. In v1 it depends on the journey
  planner.

- *Payment.* It assumes the same card or device is used throughout and
  has enough credit.

- *Caps and season tickets are not modelled*, so several journeys in one
  day can add up to more than TfL would charge.

**Differences between the versions**

GTFS v1 has no passenger types, so it carries the one price chosen by
`rider`. Fares v2 carries them all, with adult as the default.

GTFS v1 also needs an agency for each fare when the feed has several,
but the Hopper fare works across operators, so the fare cannot belong to
any one of them. By default a "Transport for London" agency is added to
own it. A journey planner that only applies a fare to its own agency's
routes would then find no fare; for those, set `fare_agency = NA` to
leave the agency blank, which a strict GTFS validator will report.

Calling the function again replaces the TfL fares it added before.

## See also

Other TfL fares:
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
[`tfl_station_zones`](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md),
[`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)

## Examples

``` r
if (FALSE) { # \dontrun{
gtfs <- transxchange2gtfs("L.zip", ncores = 2)
gtfs_v1 <- gtfs_add_tfl_fares(gtfs, fares_version = 1)
gtfs_v2 <- gtfs_add_tfl_fares(gtfs, fares_version = 2)

# different prices and a shorter Hopper period
gtfs_v2 <- gtfs_add_tfl_fares(
  gtfs, fares_version = 2,
  fares = tfl_fare_settings(adult = 1.95, hopper_minutes = 50))

# which routes were not priced, and why
routes <- attr(gtfs_v2, "tfl_fare_routes")
routes[!routes$tfl_fare, ]
} # }
```
