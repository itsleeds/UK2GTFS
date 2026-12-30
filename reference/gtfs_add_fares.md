# Add fares to a GTFS object from NeTEx fare files

High level wrapper that filters the supplied NeTEx fare files to the
desired product(s), matches each line to a GTFS route, and adds the
corresponding GTFS fare tables. Use \`fares_version\` to choose between
the original GTFS fares specification and GTFS-Fares-v2.

## Usage

``` r
gtfs_add_fares(
  gtfs,
  netex_list,
  fares_version = 1,
  trip_type = NULL,
  user_type = NULL,
  product_name = NULL,
  direction = NULL,
  latest = TRUE,
  operator_wide = FALSE,
  travel_date = Sys.Date()
)
```

## Arguments

- gtfs:

  a GTFS object (named list) as produced by \[transxchange2gtfs()\].

- netex_list:

  list of parsed NeTEx fare objects, from
  \[netex_read_fares_multiple()\].

- fares_version:

  numeric, \`1\` for the original GTFS fares (fare_attributes /
  fare_rules) or \`2\` for GTFS-Fares-v2. Default \`1\`.

- trip_type, user_type, product_name, direction:

  optional filters passed to \[netex_filter_fares()\] to choose which
  fare product(s) to convert. For \`fares_version = 1\` you should
  select a single product type (e.g. \`trip_type = "single", user_type =
  "adult"\`); if several products remain they will all be emitted but
  GTFS v1 cannot distinguish passenger types.

- latest:

  logical, where there are several versions of the fares for one
  operator, line, direction and product, use only the newest one in
  force on \`travel_date\`? Default \`TRUE\`. If none is in force, the
  last one to have started is used, or else the first one to start.

- operator_wide:

  logical, give singles and returns that name no line to the operator's
  routes? Default \`FALSE\`, see \[netex_match_routes()\].

- travel_date:

  Date or character (\`"YYYY-MM-DD"\`), the day the fares are for when
  \`latest = TRUE\`. Default today, so set it to get the same result
  from the same files later.

## Value

the GTFS object with fare tables added. There is a warning if some of
the fares have no timetable, and another if some of the routes have no
fares, each with the reasons. \[netex_fares_report()\] explains the
reasons and gives the full lists.
