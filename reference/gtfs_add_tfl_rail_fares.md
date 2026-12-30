# Add London Underground, DLR, Overground and Elizabeth line fares

Prices Tube, Docklands Light Railway, London Overground and Elizabeth
line journeys by zone in a GTFS object, as original GTFS fares (v1),
GTFS Fares v2 or both. Use it on the output of
[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
for the London file (`L.zip`) of the Traveline National Dataset, and
together with
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md)
for buses and trams.

## Usage

``` r
gtfs_add_tfl_rail_fares(
  gtfs,
  fares_version = 1,
  fares = tfl_rail_fare_settings(),
  rider = c("adult", "child", "half_fare", "railcard", "disabled_railcard"),
  time = c("offpeak", "peak"),
  bank_holidays = get_bank_holidays(),
  stations = NULL,
  pairs = NULL,
  fare_agency = "TFL",
  silent = FALSE,
  payment = c("payg", "ticket"),
  travel_date = NULL,
  travel_time = NULL,
  rail_agencies = c("LO", "XR")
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
  [`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md).

- rider:

  character, whose fare to use in GTFS v1: `"adult"` (default),
  `"child"` (11-15), `"half_fare"`, `"railcard"` or
  `"disabled_railcard"`. Only adults and children have ticket prices.

- time:

  character, which fare to use in GTFS v1: `"offpeak"` (default) or
  `"peak"`. Ignored if there is a `travel_date`.

- bank_holidays:

  dates that are off-peak all day, as a Date vector or a data frame from
  [`get_bank_holidays()`](https://itsleeds.github.io/UK2GTFS/reference/get_bank_holidays.md).
  The default downloads them. `NULL` treats bank holidays as ordinary
  days. Used in Fares v2 and with a `travel_date`.

- stations, pairs:

  data frames to use in place of
  [tfl_station_zones](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_zones.md)
  and
  [tfl_station_pairs](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md).

- fare_agency:

  character, the `agency_id` that owns the GTFS v1 fares, as in
  [`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md).

- silent:

  logical, if `FALSE` (default) a message says what was priced.

- payment:

  character, `"payg"` (default) for Oyster and contactless pay as you
  go, or `"ticket"` for a paper single ticket.

- travel_date, travel_time:

  optional date, and time as `"HH:MM"`, to give only the fares that
  apply then. Use both or neither.

- rail_agencies:

  character, the `agency_id` of the London Overground and Elizabeth line
  in the National Rail timetable. `NULL` leaves them out.

## Value

the GTFS object with fare tables added

## Details

**What is priced**

Every route whose stops are all Tube or DLR stations in `stations`, and
the routes run by `rail_agencies`. The river buses, cable car and
Woolwich Ferry have a function of their own,
[`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md).

**London Overground and Elizabeth line**

These are not in the TNDS London file, but in the National Rail
timetable converted by
[`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md).
Merge the two and then use this function, and a journey that changes
between them has one fare. In order:

1.  Add National Rail fares to the rail GTFS with
    [`gtfs_add_railfares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_railfares.md),
    if they are wanted. Use the same `payment`, `travel_date` and
    `travel_time` as here.

2.  Merge it with the TNDS one using
    [`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md).

3.  Use this function on the result.

Only journeys between stations in the London fare zones are priced.
Journeys to places like Reading or Watford Junction keep their National
Rail fare, and changing from the Tube to go there is not joined. Nor is
changing to other National Rail trains, where TfL charges a dearer
combined fare. In Fares v2 these routes move from the National Rail
network to TfL's, because a route can only be in one. GTFS v1 has no way
to say which trains a fare between two stations is for, so there it also
applies to other operators' trains, and a journey planner may find a
National Rail fare for the same journey as well.

**Choosing a fare type**

GTFS cannot hold every fare at once, so some choices are made here, when
the fares are added:

- `payment`: pay as you go, or the dearer paper ticket.

- `travel_date` and `travel_time`: the fares for one moment, the same
  kind of snapshot as in
  [`gtfs_add_railfares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_railfares.md).
  It works out whether that is peak or off-peak, and for which journeys.
  In Fares v2 it also leaves out the timeframes, for journey planners
  that do not support them.

- `rider` and `time`: in GTFS v1, which has room for one price.

[`tfl_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_types.md)
lists the choices.

**Assumptions**

- *One fare for each pair of stations.* TfL charges for the route it
  expects people to take, not the one they took, unless they touch a
  pink card reader on the way.
  [tfl_station_pairs](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md)
  holds the zones charged for each pair, mostly calculated from the
  timetable. It is less reliable for the Overground and Elizabeth line
  than for the Tube. See its help page for how often it agrees with TfL,
  and edit it to correct a pair.

- *The clock is the timetable.* The fare depends on when someone touches
  in, which is taken to be when their first train leaves. Someone
  entering at 09:28 for a 09:31 train pays the peak fare but is given
  the off-peak one.

- *Changing between nearby stations.* Leaving one station and entering
  another is one journey at the places TfL allows it. TfL's list is not
  published as data, so any two stations within `interchange_metres` of
  each other are assumed to be on it.

- *Zone 1 boundary.* Stations in both Zone 1 and Zone 2 count as Zone 1
  for the rule that evening journeys into Zone 1 are off-peak.

- *Using a bus as well* costs the bus fare in addition, as TfL charges.

- *Some Overground journeys cost more.* TfL charges its higher National
  Rail prices if it expects part of the journey to be on another
  operator's train. They are priced here as TfL journeys. See
  [tfl_station_pairs](https://itsleeds.github.io/UK2GTFS/reference/tfl_station_pairs.md).

- *Elizabeth line to Heathrow* has its own prices,
  [`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md).
  The Tube station and the Elizabeth line station at the airport
  therefore have different fares, as in reality.

- *Railcards* are assumed to give nothing off the journeys to and from
  Heathrow that cost the peak fare all day.

- *Caps and Travelcards are not modelled.*

**Differences between the versions**

Fares v2 has the peak and off-peak fares, by time and day, and every
passenger type. The times need calendar services, so `tfl_weekday` and
`tfl_weekend`, which no trip uses, are added to `calendar`. Changing
trains uses `fare_leg_join_rules`, a recent addition to GTFS; a journey
planner without support for it would charge for each train. It has one
row for each pair of platforms.

GTFS v1 has no time of day or passenger type, so it carries the one
price chosen by `rider` and `time`. It needs `stops.zone_id`, which is
set to the station. Changing trains is an unlimited transfer.

There is a rule for every pair of stations, so the whole network has
about 100,000 rules in v1 and 200,000 in v2.

Calling the function again replaces the Tube and DLR fares it added
before.

## See also

Other TfL fares:
[`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md),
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
gtfs <- gtfs_add_tfl_fares(gtfs, fares_version = 2)
gtfs <- gtfs_add_tfl_rail_fares(gtfs, fares_version = 2)

# GTFS v1 has one price per journey, here the morning peak
gtfs_v1 <- gtfs_add_tfl_rail_fares(gtfs, fares_version = 1, time = "peak")

# the fares at one date and time
gtfs_v1 <- gtfs_add_tfl_rail_fares(gtfs, travel_date = "2026-11-03",
                                   travel_time = "17:30")

# with the Overground and Elizabeth line, `rail` being from atoc2gtfs()
both <- gtfs_merge(list(rail, transxchange2gtfs("L.zip")))
both <- gtfs_add_tfl_rail_fares(both, fares_version = 2)
} # }
```
