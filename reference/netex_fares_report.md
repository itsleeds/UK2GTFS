# Summarise a set of NeTEx fare files (and optionally match to GTFS)

Produces a high level report of what is in a collection of NeTEx fare
files: how many files, operators and lines are covered, the mix of
products, trip types and passenger types, and how many files describe a
usable zonal fare triangle. If a GTFS object is supplied it also
reports, in both directions, how well the two fit: the lines with fares
but no timetable, and the routes with a timetable but no fares, each
with the reason.

## Usage

``` r
netex_fares_report(
  netex_list,
  gtfs = NULL,
  trip_type = NULL,
  user_type = NULL,
  product_name = NULL,
  direction = NULL,
  operator_wide = FALSE
)
```

## Arguments

- netex_list:

  list of parsed NeTEx fare objects, from
  \[netex_read_fares_multiple()\].

- gtfs:

  optional GTFS object; if supplied, the match with the timetable is
  included.

- trip_type, user_type, product_name, direction:

  optional filters, as in \[netex_filter_fares()\].

- operator_wide:

  logical, count singles and returns that name no line? See
  \[netex_match_routes()\].

## Value

a list with elements \`overview\` (named numeric summary),
\`by_product\`, \`by_trip_type\`, \`by_user_type\` (data.tables of
counts) and, when \`gtfs\` is given:

- match:

  the \[netex_match_routes()\] table.

- unmatched:

  distinct operator/line pairs with no GTFS route.

- fares_without_timetable:

  those pairs with the number of \`files\`, the \`reason\` and the
  \`other_operator\` that runs the line, if one does.
  \`line_public_code\` is \`NA\` for fares that name no line.

- timetables_without_fares:

  the GTFS routes with no fares: \`route_id\`, \`operator_noc\`,
  \`line\`, number of \`trips\` (where the GTFS has them), the
  \`reason\`, and \`possible_fares\`, the operator's singles and returns
  that name no line but cover the stops of the route.

The list is returned invisibly after printing a short summary.

## Details

Choose the fares you will convert with \`trip_type\`, \`user_type\` and
\`product_name\`, or a route will count as having fares when all it has
is, for example, a child's ticket. Routes like that are then given the
reason "only other kinds of fare".

## Reasons for fares without a timetable

- line is outside the area of the timetable:

  Fewer than half of the stops in the fares are used in the GTFS. The
  operator also runs in another region, whose timetable you need.

- another operator runs this line:

  The GTFS has the line at the same stops, under another operator that
  has fares of its own. Often the line has changed hands and the old
  fares are still published.

- line not in the operator's timetable:

  The stops are in the GTFS and so is the operator, but not the line. It
  may have ended, be seasonal, or be in another region's file or another
  source of timetables.

- operator not in the timetable:

  As above, but the GTFS has nothing from the operator.

- stops differ from the timetable:

  The operator has a line with this number, but the two have no stop in
  common.

- no prices in the file:

  The operator published a file without prices.

- fare names no line:

  See \`operator_wide\` in \[netex_match_routes()\].

## Reasons for timetables without fares

- operator has no fares files:

  Nothing from the operator is in the fares.

- line not in the operator's fares files:

  The operator has published fares, but not for this line. Common for
  school buses.

- only other kinds of fare:

  The line has fares, but not of the kind you chose, for example only
  for under 19s.

- only fares that name no line:

  The operator has singles or returns that may be valid here, listed in
  \`possible_fares\`. Check them before you use \`operator_wide =
  TRUE\`, as they can be excess fares or donations.

- fares for this line have no prices:

  The operator published a file without prices.
