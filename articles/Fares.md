# Adding Fares - NeTEx to GTFS (v1 and v2)

This vignette explains how to add **fares** to a GTFS feed built with
UK2GTFS, using the NeTEx fare files published by the UK **Bus Open Data
Service** (BODS). It covers where the data comes from, how the functions
fit together, and - most importantly - the conceptual mismatches between
NeTEx and GTFS that force some trade-offs when you convert. The
functions described here all live in the `netex_*` / `gtfs_add_fares*`
family and are independent of the existing timetable conversion code.

(For **heavy rail** fares - the National Rail fares feed used with
[`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md) -
see the *Heavy Rail CIF to GTFS* vignette and
[`?gtfs_add_railfares`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_railfares.md);
rail uses a completely different source format.)

## Background: two different worlds

Timetables and fares are published separately in the UK:

- **Timetables** come as **TransXChange** XML and are converted to GTFS
  with
  \[[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)\].
  This gives you `stops`, `routes`, `trips`, `stop_times` and calendars,
  but **no fares**.
- **Fares** come as **NeTEx** XML (the DfT “fxc” fares profile) in a
  separate BODS *fares* archive. NeTEx is a very large, very general
  European standard; the UK profile uses only a slice of it, but that
  slice is still far richer than anything GTFS can express.

The job of these functions is to read the NeTEx fares, line them up with
the GTFS routes you already built, and write out fares in **either**
GTFS fares specification:

- **GTFS “v1”** - the original `fare_attributes.txt` + `fare_rules.txt`
  (plus a `zone_id` on each stop).
- **GTFS-Fares-v2** - the newer, richer `areas`, `fare_products`,
  `fare_leg_rules`, `rider_categories`, `fare_media` and `networks`
  tables.

The two are genuinely different data models, so both are supported and
you choose with `fares_version`.

## The NeTEx fare model (what one file contains)

In the BODS fares archive, **one XML file describes the fares for one
line, in one direction, for one product** - for example “Beestons line
91, Inbound, Adult Single”. A single registered service therefore
spreads across many files (adult/child x single/return x
inbound/outbound).

The fares themselves are usually a **zone-to-zone fare triangle**:

- the line’s stops are grouped into a handful of **fare zones**
  (`FareZone` -\> a list of `ScheduledStopPointRef`);
- every **origin-zone / destination-zone pair** points at a **price
  band** (`DistanceMatrixElement` -\> `PriceGroupRef`);
- each **price band** has a monetary amount (`PriceGroup` -\> `Amount`).

So the meaning is “travelling from zone A to zone B on this line costs
GBP X for this passenger type”. A smaller number of files instead
describe a single **flat fare** (one price for the whole line, no
zones); these are read as a single zone-less fare.

## Reading NeTEx

``` r

library(UK2GTFS)

# 1. Unpack the BODS fares archive (follows nested zips). Keep the output
#    folder path SHORT on Windows - see "Long file paths" below.
xml_files <- netex_unzip("bodds_fares_archive_20260703.zip", exdir = "C:/nfx")

# 2. Read every file. Reading is CPU-bound, so use several cores.
netex <- netex_read_fares_multiple(xml_files, ncores = 2)

# Files that could not be parsed are reported, not fatal:
netex_read_failures(netex)
```

[`netex_read_fares()`](https://itsleeds.github.io/UK2GTFS/reference/netex_read_fares.md)
reads a single file into a small list of tidy `data.table`s (`meta`,
`stops`, `zones`, `prices`, `fares`) if you want to inspect one file
directly.

## Choosing which fares to convert

A national archive contains many products per line.
[`netex_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fare_types.md)
shows you what is available, and
[`netex_filter_fares()`](https://itsleeds.github.io/UK2GTFS/reference/netex_filter_fares.md)
lets you pick:

``` r

# What products exist?
netex_fare_types(netex)
#>    idx operator_noc line_public_code direction product_name trip_type user_type ...
#> 1:   1         BEES               91   inbound Adult Return    return     adult
#> 2:   2         BEES               91   inbound Adult Single    single     adult
#> 3:   3         BEES               91   inbound Child Single    single     child
#> ...

# Keep only adult single tickets
singles <- netex_filter_fares(netex, trip_type = "single", user_type = "adult")
```

Every attribute shown by
[`netex_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fare_types.md)
can be used as a filter (`trip_type`, `user_type`, `product_name`,
`direction`, `line_public_code`, `operator_noc`), and any combination is
valid, so all fare types are selectable.

## Matching fares to routes, and a national report

NeTEx and GTFS do not share route identifiers. The GTFS `route_id`
produced by
[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
comes from the TransXChange *ServiceCode*, whereas NeTEx identifies the
line by its public number.
[`netex_match_routes()`](https://itsleeds.github.io/UK2GTFS/reference/netex_match_routes.md)
therefore looks for, best first:

1.  the same operator and line number: NeTEx `operator_noc` and
    `line_public_code` against the operator and `route_short_name` in
    the GTFS. The operator is `agency_id` in feeds made by
    [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md),
    and `agency_noc` in the GTFS that the Bus Open Data Service makes;
2.  the same operator, with the line number written differently (`061`
    and `61`);
3.  with `operator_wide = TRUE`, a single or return for an operator’s
    whole network, for lines that have no such ticket of their own;
4.  the same line number and stops, but another operator, for fares
    published under the code of a sister company.

If the GTFS has `trips` and `stop_times`, the fares and the route must
also share stops, because one operator can have a line 1 in several
towns. The `match_type` column says which rule was used, and `reason`
says why a file has no match.

[`netex_fares_report()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fares_report.md)
counts what is left over on both sides. Give it the same filters as you
will use for the conversion:

``` r

gtfs <- transxchange2gtfs("bodds_timetable_archive.zip", ncores = 2)

report <- netex_fares_report(netex, gtfs, trip_type = "single",
                             user_type = c("adult", "anyone"))

# Lines with fares but no timetable, and why
report$fares_without_timetable
# Routes with a timetable but no fares, with their number of trips, and why
report$timetables_without_fares
```

The result depends on the overlap between the fares archive and the
timetable you built. National fares against a regional GTFS leave most
fares without a timetable, which is expected. Download both at about the
same time, as lines and their numbers change.

### Fares and timetables that have no partner

[`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md)
gives one warning for each side, with the reasons and some examples, and
the help page of
[`netex_fares_report()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fares_report.md)
explains each reason:

    Warning: Fares without a timetable: 100 of 619 lines, which were not used.
      73: line is outside the area of the timetable (BPTR X43, BPTR M2, LNUD 22, ...)
      18: line not in the operator's timetable (BPTR M6, BPTR M5, BPTR M3, ...)
      8: another operator runs this line (FBRA 619, FBRA 616, FBRA 615, ...)
      1: no prices in the file (DDIS 809H)

This is from adult singles in the October 2026 fares archive, for the 27
operators in a Traveline timetable for West Yorkshire. We looked for the
100 lines in other files, to see which gaps are real. The groups differ
a little from the reasons in the warning, which can only use the
timetable it is given: four Burnley lines, for example, have most of
their stops in this timetable but are themselves in the North West file.

| Lines | Example | Where the timetable is |
|----|----|----|
| 73 | Burnley (BPTR), Blackburn (LNUD), Stagecoach in Chesterfield (SYRK) | The Traveline files for the North West and East Midlands. Convert those regions too |
| 9 | First Bradford 619, York Pullman 213 | Same line and stops under another operator. For 8 of them the route already has that operator’s own fares. For the other, 940, the operator (HGCT) was not in this timetable |
| 9 | Team Pennine KM1, Keighley 440, Arriva 64 | Missing or out of date in Traveline, but current in the Bus Open Data Service timetables |
| 3 | Globe 39 and 198, Stott’s 389 | Only old versions, in the Bus Open Data Service timetables |
| 6 | York and Country M4 and M31, First Leeds R66 | Not found in any of the files we checked |

The 57 routes without fares, with 1.3% of the trips, are mostly real
gaps in the published data. No file in the archive has an adult single
for any of these lines:

| Routes | Example | What is published |
|----|----|----|
| 6 | Leeds Park & Ride PR1 and PR3 (FLDS), over 60% of these trips | Day passes, which name the line only in the title of the product |
| 4 | Halifax PH1, PH2 and PH6 (HCTY), Harrogate 727H (HRGT) | Fares for under 19s |
| 47 | School buses, and lines such as GAWY 61 and DDIS 82 | Nothing for the line |

A few of these may be covered by a ticket for the operator’s whole
network, such as the £2.50 “Adult Sgl Pass” for lines AL2 to AL5 and AL7
(LNGS). The report lists them in `possible_fares` rather than using
them, because the data does not say which lines they are valid on, and a
£1 “Donate” ticket looks just the same. If you know that one is right,
add it by name:

``` r

gtfs <- gtfs_add_fares(gtfs, netex_filter_fares(netex, operator_noc = "LNGS"),
                       fares_version = 2, product_name = "^Adult Sgl",
                       operator_wide = TRUE)
```

### What the national archive looks like

Reading the whole GB Bus Open Data Service fares archive (July 2026)
gives a sense of the scale and variety the functions have to cope with:

| Measure                                        | Value       |
|------------------------------------------------|-------------|
| NeTEx fare files                               | ~151,700    |
| Failed to parse                                | 0           |
| Operators / lines                              | 440 / 8,875 |
| Zonal fare files (fare triangle)               | ~77,200     |
| Flat fare files (single price)                 | ~74,500     |
| Flat fares with no line number (operator-wide) | ~42,100     |

Two things stand out. First, roughly **half of all fare files are flat
fares**, so flat-fare support is not an edge case. Second, a large share
of those flat fares carry **no line number** because they apply across
an operator’s whole network (see limitation 6).

## Producing GTFS fares

The one-step wrapper unpacks, reads, reports and attaches fares:

``` r

# GTFS v1, adult single tickets only
gtfs_v1 <- netex_fares_from_archive(
  "bodds_fares_archive_20260703.zip",
  gtfs          = gtfs,
  fares_version = 1,
  ncores        = 2,
  trip_type     = "single",
  user_type     = "adult"
)
gtfs_write(gtfs_v1, "output", name = "gtfs_with_fares_v1")

# GTFS-Fares-v2, all products at once
gtfs_v2 <- netex_fares_from_archive(
  "bodds_fares_archive_20260703.zip",
  gtfs          = gtfs,
  fares_version = 2,
  ncores        = 2
)
gtfs_write(gtfs_v2, "output", name = "gtfs_with_fares_v2")
```

Or, if you already have the parsed `netex` list, call
[`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md)
(or the lower-level
[`gtfs_add_fares_v1()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares_v1.md)
/
[`gtfs_add_fares_v2()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares_v2.md))
directly.

## How NeTEx maps onto GTFS

| NeTEx concept | GTFS v1 | GTFS-Fares-v2 |
|----|----|----|
| Fare zone -\> stops | `stops.zone_id` | `areas` + `stop_areas` |
| O/D zone pair | `fare_rules` origin/dest | `fare_leg_rules` from/to area |
| Price band amount | `fare_attributes.price` | `fare_products.amount` |
| Line | `fare_rules.route_id` | `networks` + `route_networks` |
| Passenger type (adult…) | *(not representable)* | `rider_categories` |
| Ticket medium / channel | `payment_method` (approx.) | `fare_media` |

## Limitations and trade-offs

Converting NeTEx to GTFS is lossy in both directions of the
specification. These are the issues to be aware of; where a choice
exists it is exposed as a function argument.

### 1. GTFS v1 has no passenger categories

`fare_attributes`/`fare_rules` cannot say “this price is for children”.
GTFS v1 can therefore only carry **one product** cleanly. Select it
explicitly, e.g. `trip_type = "single", user_type = "adult"`. If you
leave several products in, they will all be emitted and a rider-facing
planner will simply apply the cheapest matching fare, which is usually
wrong. **Use GTFS-Fares-v2 if you need adult *and* child, or single
*and* return.**

### 2. GTFS v1 allows only one fare zone per stop

`stops.zone_id` is a single value. But a stop can legitimately sit in
different fare zones on different lines, in different directions, or (in
the source data) even within one file. When conversions collide,
[`gtfs_add_fares_v1()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares_v1.md)
keeps the first assignment, drops the now-orphaned fare rules, and
warns. At national scale this is severe - converting the whole archive
at once reports on the order of 80,000 conflicted stops - which is
exactly why v1 is best used per route or per direction. The practical
advice is to build v1 feeds **one direction at a time**
(`direction = "inbound"` or `"outbound"`), or to use v2, where
`stop_areas` is many-to-many and a stop can belong to as many areas as
needed.

### 3. Directional fares

NeTEx fares are directional (the triangle is not symmetric). GTFS
networks are not direction-aware, so both directions’ leg rules attach
to the same network. For typical symmetric bus fares this is harmless;
where inbound and outbound prices genuinely differ, a planner cannot
always pick the right one. Areas are namespaced by direction so the data
is at least internally consistent.

### 4. Only stops present in the GTFS feed get fares

A fare zone may list stops that are not in the matched GTFS route (the
route version you converted may serve fewer stops). Zones with no stop
in the feed, and any fare rule that references them, are dropped so the
output has no dangling references.

### 5. Flat fares vs zonal fares

About half of the national archive uses **flat fares** (one price for
the whole line) rather than a zonal fare triangle. These are read
(`meta$fare_kind` is `"flat"`) and converted to a single route-wide
fare: in v1 a `fare_rule` with a `route_id` but no origin/destination;
in v2 a `fare_leg_rule` on the network with no
`from_area_id`/`to_area_id`. No `zone_id`/`areas` are produced for a
flat-fare line.

### 6. Operator-wide fares are only matched if you ask

Many flat fares (about 42,000 files nationally) carry **no line number**
because they apply to a whole operator’s network. Some are the only fare
a small operator has. Others are labelled as adult singles but are
excess fares, donations or staff discounts, which would look like very
cheap tickets. They are therefore left out unless you choose the
products you want with `product_name` and set `operator_wide = TRUE`.
They then go to the operator’s routes that have no such ticket of their
own and lie within the area of the fare. Passes are never matched.

### 7. One product/tariff per file is read

Each NeTEx file is assumed to carry one line/direction/product with a
single tariff, which matches the BODS export convention. Files that pack
multiple tariffs are read using the first.

### 8. Payment method and media are approximated

The rich NeTEx `SalesOfferPackage` (distribution channel, payment
methods, ticket type) is collapsed to a GTFS `payment_method` (v1) or a
single `fare_media` row (v2). Both default to on-board cash payment and
are exposed as arguments (`payment_method`, `fare_media_name`,
`fare_media_type`).

### 9. Long file paths on Windows

BODS NeTEx file names routinely exceed 100 characters. Nested inside
long operator-folder names they blow past the Windows 260-character path
limit, which makes extraction silently fail.
[`netex_unzip()`](https://itsleeds.github.io/UK2GTFS/reference/netex_unzip.md)
avoids this by extracting nested archives into short, sequentially-named
folders - but keep your `exdir` short as well (a short drive-root path
such as `C:/nfx` is safest).

## Parallel processing and scale

Reading the ~150,000-file national NeTEx archive is by far the expensive
step and is parallelised with `furrr`/`future`. Pass `ncores` to
[`netex_read_fares_multiple()`](https://itsleeds.github.io/UK2GTFS/reference/netex_read_fares_multiple.md)
(or the
[`netex_fares_from_archive()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fares_from_archive.md)
wrapper) to spread the work over up to ~20 cores, with a progress bar.
On a 20-core machine the full national read takes on the order of an
hour; a single operator is a few seconds.

The matching step
([`netex_match_routes()`](https://itsleeds.github.io/UK2GTFS/reference/netex_match_routes.md))
is vectorised and handles tens of thousands of routes without a per-file
loop. The conversion step (`gtfs_add_fares_*()`) runs single-core but is
fast. Files whose line does not match any route are counted in one
warning, so that running a national fares archive against a regional
GTFS does not flood the log.

[`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
has its own `ncores` argument for building the timetable feed in
parallel.

## Transport for London bus and tram fares

Transport for London (TfL) buses are not in the BODS fares archive, and
TfL does not publish a fares feed. Its bus and tram fares are simple
enough not to need one: every journey costs the same, and the **Hopper
fare** makes further bus and tram journeys free for an hour. UK2GTFS
therefore has the prices and rules built in as presets.

``` r

# The London file of the Traveline National Dataset
london <- transxchange2gtfs("L.zip", ncores = 2)

london_v1 <- gtfs_add_tfl_fares(london, fares_version = 1)
london_v2 <- gtfs_add_tfl_fares(london, fares_version = 2)
gtfs_write(london_v2, "output", name = "london_with_fares_v2")
```

### Changing the presets

The presets are the fares from 1 November 2026. The package does not
check for later changes, so compare them with [TfL’s fares
page](https://tfl.gov.uk/how-to-pay/check-travel-costs/bus-and-tram-fares).

``` r

gtfs_add_tfl_fares(
  london,
  fares_version = 2,
  fares = tfl_fare_settings(adult = 1.95, half_fare = 0.95,
                            hopper_minutes = 50)
)
```

| Setting | Preset | Notes |
|----|----|----|
| `adult` | £1.85 |  |
| `half_fare` | £0.90 | 50% discount photocards. Set to `NULL` to leave out |
| `free` | £0 | e.g. children with a Zip photocard. Set to `NULL` to leave out |
| `hopper_minutes` | 60 | `NULL` turns the Hopper fare off |
| `hopper_transfers` | unlimited | GTFS v1 can only express 0, 1, 2 or unlimited |
| `hopper_measure` | `"boarding"` | `"arrival"` is stricter. Fares v2 only |

GTFS v1 has no passenger types, so it carries one price, chosen with
`rider`.

### Which routes are priced

Only TfL buses and trams. The Underground and Docklands Light Railway,
and the river buses and cable car, have functions of their own,
described below. Coaches and other operators’ buses are left without a
fare, which GTFS defines as unknown, not free. TfL’s buses are run by
contractors, some of which also run their own buses at their own fares,
so routes are chosen by operator, route number and how much of the route
is in Greater London. Check the choice, and correct it if needed:

``` r

routes <- tfl_fare_routes(london)
routes[!routes$tfl_fare, ]

gtfs_add_tfl_fares(london, include = "123", exclude = c("456", "789"))
```

### How the Hopper fare is simplified

- **Times are timetabled, not actual.** Whether a change is in time is
  judged from scheduled departures, so late buses are ignored. Changes
  close to the limit are the uncertain ones. Try different values of
  `hopper_minutes` to see how much they matter.
- **The hour starts when the first bus leaves its stop**, standing in
  for touching in. In Fares v2 the last bus must leave within the limit.
  GTFS v1 does not say how the time is measured, so journey planners may
  differ.
- **A Tube or train journey between two buses ends the Hopper fare in
  Fares v2**, although TfL allows it, because transfer rules only join
  consecutive legs. This cannot be adjusted. In v1 it depends on the
  journey planner.
- **Daily and weekly caps and season tickets are not included.** GTFS
  cannot express them, so a day of many journeys can cost more than TfL
  would charge.

In GTFS v1 the fare belongs to an added “Transport for London” agency,
because the Hopper fare works across operators. If a journey planner
then finds no fare, set `fare_agency = NA`.

## London Underground and DLR fares

Tube and Docklands Light Railway fares depend on the zones travelled
through, whether the journey goes through Zone 1, and the time of
touching in. They are added separately, so the two functions can be used
together or on their own:

``` r

london_v2 <- gtfs_add_tfl_fares(london, fares_version = 2)
london_v2 <- gtfs_add_tfl_rail_fares(london_v2, fares_version = 2)

# GTFS v1 has no time of day, so choose the peak or off-peak fare
london_v1 <- gtfs_add_tfl_fares(london, fares_version = 1)
london_v1 <- gtfs_add_tfl_rail_fares(london_v1, fares_version = 1,
                                     time = "peak")
```

### London Overground and Elizabeth line

These are in the National Rail timetable, not the TNDS London file. To
give a journey that changes between them and the Tube one fare, as TfL
does, merge the two first:

``` r

# National Rail fares, for the journeys TfL's zones do not cover
rail <- atoc2gtfs("ttis123.zip", fares = "RJFAF123.ZIP", fares_version = 2,
                  fares_payment = "payg", fares_travel_date = "2026-11-03",
                  fares_travel_time = "08:00")
both <- gtfs_merge(list(rail, london))
both <- gtfs_add_tfl_rail_fares(both, fares_version = 2,
                                travel_date = "2026-11-03",
                                travel_time = "08:00")
```

- Journeys between stations in the London fare zones get TfL’s fare.
  Others, such as to Reading, keep the National Rail one.
- The Elizabeth line has its own prices to Heathrow, which can be
  changed with
  [`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md).
  The Tube from Heathrow is cheaper.
- Changing between the Tube and other National Rail trains is not
  joined. TfL charges a combined fare, and a journey planner adds the
  two up.
- `rail_agencies = NULL` leaves the Overground and Elizabeth line as
  they are.

### Choosing a fare type

GTFS cannot hold every kind of fare at once, so choose when adding them.
[`tfl_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_types.md)
lists the choices.

``` r

# paper tickets, not pay as you go
gtfs_add_tfl_rail_fares(london, fares_version = 2, payment = "ticket")

# only the fares at one moment, with peak or off-peak worked out for each
# journey. Also useful for journey planners that do not support timeframes
gtfs_add_tfl_rail_fares(london, fares_version = 2,
                        travel_date = "2026-11-03", travel_time = "17:30")

# GTFS v1 has room for one passenger type
gtfs_add_tfl_rail_fares(london, fares_version = 1, rider = "railcard",
                        time = "offpeak")
```

### Changing the presets

The prices are the pay as you go fares from March 2026, with TfL’s
correction of July 2026. Compare them with [TfL’s fares
page](https://tfl.gov.uk/how-to-pay/check-travel-costs/tube-and-rail-fares),
because the package does not check for later changes.

``` r

prices <- tfl_zone_fares()
prices$adult_peak[prices$inner_zone == 1 & prices$outer_zone == 2] <- 3.80

gtfs_add_tfl_rail_fares(
  london,
  fares_version = 2,
  fares = tfl_rail_fare_settings(zone_fares = prices,
                                 peak_morning = c("06:30:00", "10:00:00"))
)
```

| Setting | Preset | Notes |
|----|----|----|
| `zone_fares` | [`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md) | Adult and child (11-15) prices for each range of zones |
| `half_fare` | 0.5 | Share of the adult fare paid with a 50% discount photocard |
| `railcard` | 2/3 | Share of the off-peak fare paid with a railcard on Oyster |
| `child`, `free` | `TRUE` | Whether to include these passengers. Fares v2 only |
| `peak_morning` | 06:30 to 09:30 | Mondays to Fridays, not bank holidays |
| `peak_evening` | 16:00 to 19:00 | Mondays to Fridays, not bank holidays |
| `evening_to_zone1_offpeak` | `TRUE` | Evening journeys into Zone 1 are off-peak |
| `heathrow_always_peak` | `TRUE` | Heathrow journeys through Zone 1 are always peak |
| `heathrow_fares` | [`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md) | Elizabeth line prices to and from Heathrow |
| `interchange_metres` | 350 | See below. Fares v2 only |

### How the fares are simplified

- **Which zones are charged for is partly calculated.** TfL charges for
  the route it expects, but does not publish it. `tfl_station_pairs`
  holds the answer for each pair of stations, from the timetable and
  from looking up the uncertain pairs in TfL’s single fare finder. In
  random samples it gave TfL’s price for 99% of Tube and DLR pairs
  outside Zone 1, and for 85% of pairs with an Overground or Elizabeth
  line station. To correct others, edit the table and pass it as
  `pairs`.
- **Times are timetabled.** Peak or off-peak is decided by when the
  first train leaves, not when someone touches in a few minutes earlier.
- **Walking between nearby stations.** TfL treats this as one journey at
  some places. Its list is not published as data, so any two stations
  within `interchange_metres` count.
- **Changing trains needs `fare_leg_join_rules`** in Fares v2. This
  table is new, and a journey planner that ignores it will charge for
  every train.
- **Some Overground journeys cost more than shown**, because TfL charges
  its higher National Rail prices if it expects another operator’s train
  to be used for part of the way.
- **Caps and Travelcards are not included.** GTFS cannot express them. A
  cap limits what a day’s journeys cost in total, so a single journey is
  normally charged in full.

## River buses, the cable car and the Woolwich Ferry

These have prices of their own and are outside TfL’s daily cap:

``` r

london_v2 <- gtfs_add_tfl_river_fares(london_v2, fares_version = 2)

# tickets bought in the app
gtfs_add_tfl_river_fares(london, payment = "online")

# a cheaper cable car
gtfs_add_tfl_river_fares(london,
                         fares = tfl_river_fare_settings(cable_car = 5))
```

River buses charge by zone (West, Central and East), with a lower price
for some short crossings. With pay as you go, their off-peak time is
06:35 to 09:27 on Mondays to Fridays, and every other time is peak. The
prices were read from the [operator’s
site](https://www.thamesclippers.com/plan-your-journey/ticket-information)
in December 2026. Returns, season tickets and discounts for Travelcard
holders are not included.
