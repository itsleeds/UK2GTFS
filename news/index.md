# Changelog

## UK2GTFS (development version)

- [`ATOC_shapes()`](https://itsleeds.github.io/UK2GTFS/reference/ATOC_shapes.md),
  and so `atoc2gtfs(shapes = TRUE)`, no longer leaves out most shapes.
  The first call of a trip has no line leading to it, which was taken to
  mean that the trip could not be routed, so the trip was skipped.
  `shape_dist_traveled` also always starts at zero; it could include the
  distance from the last stop of the previous trip.
- New
  [`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md)
  adds Transport for London’s flat bus and tram fare and the Hopper fare
  to a GTFS object, such as the TNDS London file converted with
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md),
  as GTFS v1 fares, GTFS Fares v2 or both. TfL has no fares feed, so the
  prices, Hopper period and operators are presets that can be changed
  with
  [`tfl_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_settings.md)
  and
  [`tfl_operators()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_operators.md).
  [`tfl_fare_routes()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_routes.md)
  reports which routes are priced and why the others are not. See the
  *Adding Fares* vignette for how the Hopper fare is simplified.
- New
  [`gtfs_add_tfl_rail_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_rail_fares.md)
  does the same for the London Underground and Docklands Light Railway,
  whose fares depend on zones, on going through Zone 1 and on the time
  of day. The prices
  ([`tfl_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_zone_fares.md)),
  peak times and other rules
  ([`tfl_rail_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_rail_fare_settings.md)),
  station zones (`tfl_station_zones`) and the zones charged between each
  pair of stations (`tfl_station_pairs`) can all be changed. GTFS v1 has
  no time of day, so it carries either the peak or the off-peak fare.
  `payment` chooses pay as you go or paper tickets, and `travel_date`
  with `travel_time` gives only the fares at that moment. In a GTFS
  merged from the TNDS London file and the National Rail timetable it
  also prices the London Overground and Elizabeth line, so that a
  journey mixing them with the Tube has one fare, with the Elizabeth
  line’s own prices to Heathrow
  ([`tfl_heathrow_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_heathrow_fares.md)).
- New
  [`gtfs_add_tfl_river_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_river_fares.md)
  prices London’s river buses, cable car and Woolwich Ferry, with
  presets in
  [`tfl_river_fare_settings()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_fare_settings.md),
  [`tfl_river_zone_fares()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_river_zone_fares.md)
  and
  [`tfl_piers()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_piers.md).
  [`tfl_fare_types()`](https://itsleeds.github.io/UK2GTFS/reference/tfl_fare_types.md)
  lists the kinds of fare each of the three functions can use.
- [`gtfs_add_railfares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_railfares.md)
  converts the Oyster and contactless prices in the National Rail fares
  feed. Before, only the off-peak ones were, so London Overground and
  Elizabeth line journeys in the peak had the price of a paper ticket:
  GBP 7.00, not GBP 2.30, from Highbury & Islington to Stratford. The
  new `payment` argument (`fares_payment` in
  [`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md))
  chooses tickets, pay as you go or both, and in Fares v2 pay as you go
  fares have Oyster and contactless as their `fare_media`. Results
  change for London and other pay as you go areas; use
  `payment = "ticket"` for tickets alone.
- [`gtfs_add_railfares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_railfares.md)
  with a `travel_date` but no `travel_time` also applies the all-day
  restrictions that the feed writes as starting at 00:01.
- [`gtfs_validate_internal()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_validate_internal.md)
  checks `fare_leg_join_rules` and the timeframes in `fare_leg_rules`.
  [`gtfs_clip()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clip.md)
  and
  [`gtfs_force_valid()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_force_valid.md)
  keep calendar services that only fare timeframes use, and
  [`gtfs_clip()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clip.md)
  keeps agencies that only fares use.
- [`gtfs_validate_internal()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_validate_internal.md)
  accepts `fare_media_type = 3` (contactless bank cards), which GTFS
  Fares v2 allows.
- [`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md)
  and
  [`netex_fares_from_archive()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fares_from_archive.md)
  no longer replace the bus fares in force with ones that start later.
  The new `travel_date` argument, today by default, sets the day the
  fares are for.
- Bus fares can be added in Fares v2 to a GTFS that already has fares,
  such as those from
  [`gtfs_add_tfl_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_tfl_fares.md).
  Before, `rider_categories` could have two “adult” rows and two
  defaults, which is not valid. Routes that already have Fares v2 fares
  from another source keep them, with a warning.
- [`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md)
  and
  [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  no longer stop with “numbers of columns of arguments do not match” on
  a GTFS made by
  [`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md)
  from the results of
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md).

## UK2GTFS 0.4.2

### CRAN preparation & modernisation

- Migrated HTTP requests and downloads from `httr` to `httr2`
  (`check_data()`, `download_data()`, `nrdp_authenticate()`,
  [`nrdp_timetable()`](https://itsleeds.github.io/UK2GTFS/reference/nrdp_timetable.md),
  [`nrdp_fares()`](https://itsleeds.github.io/UK2GTFS/reference/nrdp_fares.md),
  [`nrdp_routing()`](https://itsleeds.github.io/UK2GTFS/reference/nrdp_routing.md)),
  with explicit request timeouts and graceful error/warning handling
  when remote services are unreachable.
- Added offline `httr2` mocked tests (`test_httr2.R`) and guarded online
  integration tests with
  [`testthat::skip_on_cran()`](https://testthat.r-lib.org/reference/skip.html),
  `skip_if_offline()`, and temporary `UK2GTFS_DATA_DIR` isolation so
  checks never write to user directories.
- Improved CRAN Repository Policy compliance: ensured
  [`utils::data()`](https://rdrr.io/r/utils/data.html) loads into
  [`environment()`](https://rdrr.io/r/base/environment.html) rather than
  `.GlobalEnv`, restored prior
  [`future::plan()`](https://future.futureverse.org/reference/plan.html)
  states via [`on.exit()`](https://rdrr.io/r/base/on.exit.html), wrapped
  network downloads in
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) with
  `mode = "wb"` and informative messages, used isolated temporary
  directories in
  [`gtfs_write()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_write.md)
  and
  [`nptdr2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/nptdr2gtfs.md),
  removed unused global-variable NOTEs, fixed URLs and typos, replaced
  `\dontrun{}` with runnable synthetic examples where possible, and
  capped vignette/example examples to `ncores = 2`.
- Updated CI workflows (added Windows `r: devel` to
  `check-standard.yaml` and added R-hub v2 workflow
  `.github/workflows/rhub.yaml`) and `cran-comments.md`.

### Bug fixes

- [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  reads the times vehicle journeys give themselves
  (`VehicleJourneyTimingLink`), which replace their journey pattern’s.
  Many Bus Open Data Service files give a zero `RunTime` on every link
  of the pattern and the real times only there, so every stop of those
  trips had the same time: 47% of trips in and around West Yorkshire in
  October 2026, among them all of First’s and Transdev’s. Running times,
  wait times and activities are read, and a journey that refers to
  another (`VehicleJourneyRef`) takes that journey’s. It also warns how
  many trips have no running time at all.

### New features

- Better matching of bus fares to timetables in
  [`netex_match_routes()`](https://itsleeds.github.io/UK2GTFS/reference/netex_match_routes.md):
  - finds the operator in `agency_noc`, so it works with the GTFS files
    that the Bus Open Data Service makes. Before, their fares were
    matched on line number alone and could go to another operator’s
    line;
  - needs a stop in common, gives fares to every route of a line rather
    than the first, allows for line numbers written differently, and
    matches fares published by a sister company. Singles for an
    operator’s whole network are matched with `operator_wide = TRUE`;
  - **a file now has one row for each route it matches**, and the new
    columns `match_type` and `reason` explain each result.
- [`netex_fares_report()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fares_report.md)
  now counts the fares without a timetable and the timetables without
  fares, with the reasons, and takes the same filters as
  [`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md).
  It says when a line is outside the area of the timetable or has
  another operator, and lists tickets that might cover a route without
  fares.
- [`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md)
  now warns about fares without a timetable and timetables without
  fares, with the reasons and examples. The fares vignette describes the
  gaps found in the October 2026 data for West Yorkshire.
- [`netex_read_fares()`](https://itsleeds.github.io/UK2GTFS/reference/netex_read_fares.md)
  is more than twice as fast, reads the zone prices in Stagecoach files
  (which were read as flat fares), and returns every line in a file as
  `lines`.
- [`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md)
  uses the newest version of each fare (`latest = TRUE`), no longer
  mixes up zones that share an id, and in GTFS v1 keeps the fares of
  files that list boarding and alighting zones separately.
- [`netex_filter_fares()`](https://itsleeds.github.io/UK2GTFS/reference/netex_filter_fares.md)
  accepts several values, such as `user_type = c("adult", "anyone")`.
- New
  [`gtfs_deduplicate_copies()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate_copies.md)
  removes one timetable published twice by two files.
  [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  needs identical times at every stop under one operator name, so it
  misses copies whose publishers interpolate the stops between timing
  points differently or name the operator differently - in the November
  2026 TNDS, Arriva’s X6 in both the East and West Midlands zips
  (“Arriva” against “Arriva Midlands”) and London route 439 as both
  Transport for London’s current file and Go-Ahead’s superseded 2024
  export. Two services of one line and mode are copies when at least 80%
  of one’s journeys leave the same first stop at the same minute as the
  other’s; the lower ranked copy (the older calendar, then fewer stops,
  then fewer journeys) loses those journeys on the dates both run. Dates
  are respected: a superseded open-ended file keeps its journeys before
  its successor starts. Every pair found is described in the
  `"copies_report"` attribute.
- New
  [`conversion_report()`](https://itsleeds.github.io/UK2GTFS/reference/conversion_report.md)
  and
  [`write_conversion_report()`](https://itsleeds.github.io/UK2GTFS/reference/conversion_report.md):
  what a conversion decided, after the fact.
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  now records its settings, one row per input file (kept, dropped,
  truncated or added, the filter rule and reason, and the file it gave
  way to), the files that failed to import or convert, and where every
  stop’s position came from.
  [`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md),
  [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  and
  [`gtfs_deduplicate_copies()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate_copies.md)
  add what they removed, and
  [`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md)
  stacks the reports of the feeds it merges.
  [`write_conversion_report()`](https://itsleeds.github.io/UK2GTFS/reference/conversion_report.md)
  saves it as CSV tables with a Markdown summary.
- [`txc_filter_files()`](https://itsleeds.github.io/UK2GTFS/reference/txc_filter_files.md)
  returns a `"filter_report"` attribute: the decision, rule, reason and
  successor for every file.

### Bug fixes

- [`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md)
  no longer runs a cancelled train when the same train also has overlays
  on other dates. The rows that fill the gaps between overlays lost the
  train’s original UID, so its cancellations had nothing to match.

## UK2GTFS 0.4.1

### New features

- [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  gains `stop_locations`, choosing where stop coordinates come from:
  `"naptan_fill"` (the new default: NaPTAN, and the TransXchange file’s
  own location for any stop NaPTAN lacks), `"naptan"` (NaPTAN only, the
  previous behaviour), `"txc"` (the files only) or `"txc_fill"` (the
  files, then NaPTAN). Previously only NaPTAN was used, so a stop
  missing from the NaPTAN table passed in - typically one created after
  it was downloaded - got no coordinates, and
  [`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md)
  then removed it and every call at it, although files that define their
  stops in full (Transport for London’s, for example) say exactly where
  it is. A stop defined by several files takes the median of their
  positions. The result carries a `"stop_location_report"` attribute
  comparing the two sources for every stop, and the conversion reports
  how many stops each source located.

### Bug fixes

- The list of a file’s declared stops now includes stops given as full
  `<StopPoint>` definitions (`<AtcoCode>`), not only
  `<AnnotatedStopPointRef>` ones. This only changed the order of rows in
  `stops`.
- [`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md)
  now reports how many stops it removes for having no coordinates, and
  how many stop_times go with them, instead of removing them silently.

## UK2GTFS 0.4.0

### Breaking changes

- Coach services are now coded with GTFS extended route type **200**
  instead of 3 (bus). This affects
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  (e.g. the TNDS NCSD national coach archive) and
  [`nptdr2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/nptdr2gtfs.md)
  (ATCO-CIF `COACH` vehicle types), and matches the coding used by the
  DfT’s Bus Open Data Service GTFS feeds. Analyses that previously
  relied on coach being folded into `route_type == 3` should now select
  `route_type %in% c(3, 200)`.
- [`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md)
  now always returns `stop_times` and `frequencies` time columns as
  lubridate Periods (the class
  [`gtfs_read()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_read.md)
  produces), whatever mix of classes the inputs used.

### New features

- [`txc_filter_files()`](https://itsleeds.github.io/UK2GTFS/reference/txc_filter_files.md)
  now reconciles registrations of the same service whose operating
  periods overlap, controlled by `resolve_overlaps` (default TRUE). Its
  existing rules key on `ServiceCode`, which catches a re-upload of one
  registration but not a re-registration: some publishers, Transport for
  London among them, mint a new `ServiceCode` each time a service is
  re-registered, so every code appears once and nothing is detected even
  though both files describe the same service over overlapping dates.
  Files are now additionally grouped by `NationalOperatorCode` +
  `Description` + the lines they publish, and overlaps resolved by
  truncating the operating period rather than deleting a file: where a
  later registration replaces an earlier one the earlier `EndDate` is
  closed the day before the successor starts, and where two share a
  start date the longer one’s `StartDate` moves past the shorter. Only
  where the periods are identical, and truncation cannot separate them,
  is a file dropped (the most recently created is kept). A file whose
  period is emptied is dropped; where one period lies wholly inside
  another both are kept and reported, as a single `OperatingPeriod`
  cannot express a gap. Because this works from declared identity and
  declared validity rather than from journey times, it cannot merge two
  services that merely run at similar times. Files whose period was
  truncated are written as copies to `out_dir`; the originals are never
  modified. This also removes the previous limitation that a future
  timetable and the currently operative file were both counted once the
  future timetable began.
- [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  removes journeys a feed describes more than once. A copy is removed
  only when the whole itinerary matches - every stop, arrival, departure
  and boarding code - and every date it runs is also run by a copy that
  is kept, so no date loses service. `match_route`, `match_operator` and
  `match_block` control how much of the route has to agree. The defaults
  ignore `block_id` (feeds routinely fill it with a per-revision hash,
  so two copies of one journey never agree on it) and group operators by
  name rather than by `agency_id` (one operator is regularly filed under
  several agency records).
- [`get_noc()`](https://itsleeds.github.io/UK2GTFS/reference/get_noc.md)
  downloads Traveline’s National Operator Codes register, and
  [`noc_operator_key()`](https://itsleeds.github.io/UK2GTFS/reference/noc_operator_key.md)
  uses it to resolve GTFS agency records to the company they belong to -
  by operator code where the feed carries one, otherwise by matching the
  trading, licence or legal name.
  [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  accepts it as `match_operator = "noc"`, which joins records sharing
  neither an id nor a name: TNDS files Stagecoach London both as `ELBG`
  and, where the operator reference was never resolved to a code, as
  `IF` “EAST LONDON BUS & COACH COMPANY LIMITED”.
- [`operator_mode_overrides()`](https://itsleeds.github.io/UK2GTFS/reference/operator_mode_overrides.md)
  lists operators known to declare the wrong `Mode` in their
  TransXChange registrations, and
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  now applies it. The first entry is Nottingham Express Transit, whose
  tramway is registered as a bus. `clean_route_type()` is now case
  insensitive and understands `trolleyBus` (GTFS route type 11).
- Fares support. GTFS fare tables (both the original `fare_attributes`/
  `fare_rules` specification and GTFS Fares v2) can now be built from:
  - the National Rail fares feed (RSPS5045) via
    [`atoc_fares_read()`](https://itsleeds.github.io/UK2GTFS/reference/atoc_fares_read.md)
    and
    [`gtfs_add_railfares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_railfares.md),
    including child/railcard discounts and optional scenario snapshots
    (`travel_date`/`travel_time`/`booking_date`), also available
    directly from
    [`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md)
    via the new `fares*` arguments.
  - Bus Open Data Service NeTEx fare files via
    [`netex_read_fares()`](https://itsleeds.github.io/UK2GTFS/reference/netex_read_fares.md),
    [`netex_match_routes()`](https://itsleeds.github.io/UK2GTFS/reference/netex_match_routes.md),
    [`gtfs_add_fares()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_add_fares.md)
    and the
    [`netex_fares_from_archive()`](https://itsleeds.github.io/UK2GTFS/reference/netex_fares_from_archive.md)
    wrapper, with parallel reading for the national archive.
- [`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md)
  gains `shapes = TRUE`: heavy rail services are routed over an internal
  map of the UK rail network to build `shapes.txt` (with `shape_id` in
  `trips` and `shape_dist_traveled` in `stop_times`), using the
  [`ATOC_shapes()`](https://itsleeds.github.io/UK2GTFS/reference/ATOC_shapes.md)
  function, which can also be run on an existing gtfs object.
- New vignettes: *Adding Fares* (NeTEx) and *NPTDR to GTFS*; expanded
  ATOC, GTFS and TransXChange vignettes.
- [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  gains `filter_duplicate_files`/`filter_date` (and the underlying
  [`txc_filter_files()`](https://itsleeds.github.io/UK2GTFS/reference/txc_filter_files.md))
  to drop superseded revisions of the same service when converting
  archives such as the BODS change archive, and now extracts nested zip
  archives automatically.
- TransXChange services containing several `Line`s now produce one GTFS
  route per line, with journeys assigned via their `LineRef`.
- [`gtfs_stop_frequency()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_stop_frequency.md)
  and
  [`gtfs_trips_per_zone()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trips_per_zone.md)
  now support frequency-based services (`frequencies.txt`): every
  departure implied by a frequency window is counted, in its correct
  time band.
  [`gtfs_trim_dates()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trim_dates.md)
  keeps the `frequencies` table consistent with the trimmed trips.
- The subsetting and cleaning functions
  ([`gtfs_clip()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clip.md),
  [`gtfs_trim_dates()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trim_dates.md),
  [`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md),
  [`gtfs_force_valid()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_force_valid.md))
  now keep all the optional tables consistent with the subset feed:
  shapes, frequencies, transfers, pathways, the GTFS v1 fare tables
  (fare_attributes/fare_rules) and the GTFS Fares v2 tables (areas,
  stop_areas, networks, route_networks, fare_leg_rules,
  fare_transfer_rules, fare_products, rider_categories, fare_media).
- [`gtfs_compress()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_compress.md)
  now also rewrites the ids referenced by shapes, frequencies, pathways,
  stop_areas, fare_rules and route_networks (it previously only handled
  the core tables and transfers), and compresses `shape_id`s.
- [`gtfs_validate_internal()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_validate_internal.md)
  has been rewritten as a comprehensive validator: it checks required
  tables/columns for every GTFS table (including the fare tables),
  duplicated primary keys, referential integrity of every foreign key,
  coordinate ranges, enum values, colour/currency/date/time formats,
  time ordering along trips, calendar logic and feed logic, and reports
  at Error/Warning/Note severities. It now invisibly returns a data
  frame of the problems found.

### Bug fixes

- Every converter now applies one set of mode rules, so a `route_type`
  means the same thing whichever source a feed came from. The sources
  disagree with each other and with themselves: the Docklands Light
  Railway is metro in NPTDR and heavy rail in TNDS, the Glasgow Subway
  is metro in NPTDR and a tram in TNDS, the Gatwick inter-terminal
  shuttle is metro in five of eight TNDS snapshots and a tram in the
  rest, and the Bluebell Railway is a tram in the 2018 snapshot, heavy
  rail in 2021 and a bus in 2025. NPTDR is worse still: its “METRO”
  vehicle type is a catch-all covering the Underground, every British
  tramway, the airport people movers and a long tail of heritage
  railways alike, and it files the London Underground as a bus in 2004
  and Sheffield Supertram as a bus in most years.

  [`standard_mode_overrides()`](https://itsleeds.github.io/UK2GTFS/reference/standard_mode_overrides.md)
  settles it: heritage and minor railways are rail (2); the London
  Underground, the Tyne and Wear Metro, the Glasgow Subway and the
  Docklands Light Railway are metro (1); the airport people movers and
  the street and segregated tramways are trams (0). It keys on the
  NaPTAN stop names, which name the system and are spelt the same way in
  every source and every year, where operator codes are not - Manchester
  Metrolink appears in NPTDR as 1973, 1976, 2001, 2016 and 2024 in
  successive archives, and some of those codes carry ordinary bus routes
  as well. A route is reassigned only where at least 80% of the stops it
  calls at belong to one system, a threshold a bus passing a tram stop
  never reaches; three systems whose stops cannot identify them (the
  Underground, the Birmingham Air-Rail Link and the Weardale Railway)
  are matched on their operator code instead.

  Applied by
  [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md),
  [`nptdr2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/nptdr2gtfs.md)
  and
  [`atoc2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/atoc2gtfs.md).
  On the October 2025 TNDS snapshot it moves the DLR to metro (14,683
  trips), the Glasgow Subway to metro (870), the Gatwick shuttle to
  tram (492) and four heritage railways to rail; on the 2004 NPTDR
  archive it moves 87 London Underground routes out of the bus totals.
  No bus operator is touched by any of it.

- `txc_filter_files(resolve_overlaps = TRUE)` now groups files on a
  normalised `Description`, and leaves the description out of the key
  altogether for a named line on fixed track. It grouped on the raw
  string, and publishers retype the description with each
  re-registration: Transport for London’s four October 2021 Central line
  files say “Ealing Broadway”, “Ealing Broaddway” and list the same
  places in two different orders, so three of the four sat in groups of
  their own with nothing to overlap with, and the line converted into
  the feed twice over the same dates. Case, punctuation and word order
  are now ignored, and where the `Mode` is not a bus, coach or
  trolleybus the operator code and line name identify the service on
  their own - a named line on rails is unique to its operator in a way a
  bus route number is not. Bus and coach keep the description, because
  one operator really can run a route “1” in two towns.

- [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  now writes the TransXChange `ServiceCode` into `routes.route_desc`, as
  a `[ServiceCode: ...]` suffix. It is the only thing that says which
  registration a route was converted from, and without it two files
  describing one line are indistinguishable in the feed.

- [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  gains `fixed_track`, the `route_type`s whose journeys are identified
  by their two termini and the times there rather than by every call in
  between - tram, metro and rail (`c(0, 1, 2)`) by default. Two trains
  of one line cannot leave the same terminus at the same minute of the
  same day and arrive at the same terminus at the same minute and still
  be two trains, so on fixed track the exact itinerary test asks for
  more than the railway requires: an operator publishing one line twice
  writes the copies from different working timetables, and they differ
  by a minute here and a call there without being two journeys. Where
  Transport for London published the Central line twice over the same
  dates, the exact test removed none of the October 2025 duplication and
  this removes all of it. Buses are deliberately not in the default,
  because a bus route’s own vehicles do run a minute apart and the same
  relaxation there would delete real service. Every other test is
  unchanged, including the operating-date test, so nothing is removed
  that would leave a date with less service. Pass
  `fixed_track = integer(0)` for the previous behaviour.

- [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  no longer blanks a `route_short_name` longer than six characters. The
  name was removed to satisfy a validator notice that `route_short_name`
  should be short, but GTFS sets no length limit and the notice is
  advisory, while the blanking silently exempted the route from
  deduplication:
  [`gtfs_deduplicate()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_deduplicate.md)
  groups routes by operator, mode and `route_short_name`, and an unnamed
  route has to stand alone, so two copies of one line could never be
  compared. Bus route numbers are short and were rarely affected, but
  line names are not - between 88% and 95% of London Underground trips
  in every TNDS snapshot sat on a route blanked this way, and every
  Underground line name over six characters was lost (Central,
  Piccadilly, Metropolitan, Bakerloo, District, Northern, Victoria,
  Jubilee), sparing only Circle. The abbreviations and the space removal
  that shorten a name are unchanged, so no route that already had a name
  gets a different one; routes that had none now carry the published
  line name.

- [`transxchange_import()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange_import.md)
  no longer rejects a `ServicedOrganisation` that carries descriptive
  elements alongside `WorkingDays`/`Holidays`. The structure check only
  allowed `OrganisationCode`, `Name`, `WorkingDays`, `Holidays` and
  `ParentServicedOrganisationRef`, so a valid `PrivateCode`,
  `PostalAddress`, `ServicedOrganisationClassification`,
  `NatureOfOrganisation`, `PhaseOfEducation`, `ContactPerson` or
  `ContactTelephoneNumber` failed the whole file with “Unknown Structure
  in ServicedOrganisations”. An unrecognised element is now tolerated
  unless it contains dates, which would mean operating dates were being
  dropped silently. On the July 2026 BODS TransXChange archive this
  recovered 61 files, mostly school and coach services.

- [`transxchange_import()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange_import.md)
  no longer fails on XML comments inside a `JourneyPatternSection`.
  Timing links were counted with `xml_length(only_elements = FALSE)`,
  which counts comment nodes too, so `JPS_id` came back longer than
  every other column and the file failed with “arguments imply differing
  number of rows”. Recovered 7 files in the same archive.

- [`transxchange_import()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange_import.md)
  returns `NULL` with a warning for a file whose `<VehicleJourneys/>`
  element is empty, instead of failing with “replacement has 1 row, data
  has 0”. Such a file has no trips to convert.

- [`transxchange2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/transxchange2gtfs.md)
  treats a `ServicedOrganisationDayType/DaysOfOperation` reference as
  restrictive. It means the journey runs *only* on that organisation’s
  dates — typically a school’s holidays — but it was converted by
  leaving the weekly calendar untouched and adding `exception_type = 1`
  rows on those dates. Under GTFS semantics an added date on a day the
  calendar already operates does nothing, so the journey ran every week
  alongside the term-time journey it was meant to replace, and it also
  gained service on days of the week it never runs (a Saturday-only
  journey was forced to run on weekdays and Sundays inside the term
  ranges). The journey is now clipped to the span the organisation’s
  ranges cover, with the days between ranges excluded, by the new
  `include_trips()` — the mirror of the existing `exclude_trips()`.
  `SpecialDaysOperation/DaysOfOperation` remains additive, as it should:
  it means “also run on these extra dates”. On the TNDS London route 69
  for February 2026 this takes an ordinary weekday from 574 journeys to
  the published 286, leaves half-term at 288 and Saturday and Sunday
  unchanged at 272 and 204, and reduces `calendar_dates.txt` because the
  redundant additions are gone.

- [`gtfs_trim_dates()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trim_dates.md)
  no longer discards services defined only in `calendar_dates.txt`. The
  GTFS specification allows a `service_id` with no `calendar.txt` row,
  in which case it runs on exactly the dates added with
  `exception_type = 1`. Such services (and their trips, stop times and
  exceptions) were dropped outright, so anything downstream of the trim
  under-counted them as zero — including
  [`gtfs_trips_per_zone()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trips_per_zone.md)
  and
  [`gtfs_stop_frequency()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_stop_frequency.md),
  which trim before counting. The DfT’s Bus Open Data Service GTFS
  relies on these services for school-holiday timetables: in its
  2026-02-04 national feed 1,544 services carrying 4.9% of all trips
  have no `calendar.txt` row, and over a 28-day February window that
  removed 4.3% of counted bus journeys across 4,793 of 13,153 bus
  routes. Services whose added dates all fall outside the window are
  still dropped, as before.

- [`importMCA()`](https://itsleeds.github.io/UK2GTFS/reference/importMCA.md)
  reads TIPLOC Delete (TD) records correctly and parses association
  dates as yymmdd per RSPS5046.

- `station2transfers()` no longer emits transfers with missing stop ids,
  and writes integer `transfer_type`/`min_transfer_time`.

- [`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md),
  [`gtfs_force_valid()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_force_valid.md)
  and
  [`gtfs_compress()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_compress.md)
  now keep `transfers.txt` consistent with the stops table.

- [`gtfs_interpolate_times()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_interpolate_times.md)
  only splits and processes the trips that actually contain duplicated
  stop times. It previously split every trip in the feed into its own
  data frame, which built lists of millions of small tibbles for
  national feeds and exhausted memory when dispatched to parallel
  workers.

- [`nptdr2gtfs()`](https://itsleeds.github.io/UK2GTFS/reference/nptdr2gtfs.md)
  reads ATCO-CIF files as Latin-1: under a UTF-8 locale, accented
  characters in place names produced invalid UTF-8 strings that aborted
  the import.

- ATOC calendar overlays that cross a Monday–Sunday week boundary no
  longer crash (`makeAllOneDay()`) or select operating dates outside the
  entry’s own date range (`makeAllOneDay()` and `expandAllWeeks()`
  counted weeks from the raw duration instead of the Monday-aligned
  weeks the entry touches). This also affected the splitting of
  multi-day cancellations.

- [`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md)
  no longer corrupts lubridate Period time columns:
  [`data.table::rbindlist()`](https://rdrr.io/pkg/data.table/man/rbindlist.html)
  silently truncated the S4 columns produced by
  [`gtfs_read()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_read.md),
  so merging feeds read from disk aborted with a vctrs size mismatch (or
  worse, mis-assigned times). Time-of-day columns are now normalised to
  seconds for the merge and restored to Periods afterwards.

- [`gtfs_read()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_read.md)
  now reads `frequencies.txt` with proper types (character `trip_id`,
  Period `start_time`/`end_time`), and coerces `*_id` columns of
  non-core tables to character so numeric-looking ids still join against
  the core tables.

- [`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md)
  no longer drops all but one `calendar_dates` exception per service
  when condensing service patterns.

- [`gtfs_stop_frequency()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_stop_frequency.md)
  and
  [`gtfs_trips_per_zone()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trips_per_zone.md)
  apply `calendar_dates` exceptions with correct GTFS semantics (no more
  negative trip counts).

- [`gtfs_write()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_write.md)
  accepts plain data.frames as well as data.tables, and writes unknown
  stop times as empty fields instead of `"NA:NA:NA"`.

- [`gtfs_interpolate_times()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_interpolate_times.md)
  no longer fails when some trips contain NA times, and returns
  `stop_times` as a data.frame (Period columns are not safe to
  row-subset in a data.table).

- [`get_naptan()`](https://itsleeds.github.io/UK2GTFS/reference/get_naptan.md)
  returns numeric coordinates.

- NPTDR conversion handles HHMM times and empty exception tables.

- Package state is kept in an internal cache environment instead of
  modifying locked namespace bindings;
  [`load_data()`](https://itsleeds.github.io/UK2GTFS/reference/load_data.md)
  loads into the caller’s environment instead of the global environment.

- [`gtfs_validate_internal()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_validate_internal.md)
  no longer stops with “missing value where TRUE/FALSE needed” when
  `calendar` has a missing day-of-week flag. The flag is reported as an
  invalid value, as before, and the check for services that can never
  run now treats it as a day the service does not operate.
