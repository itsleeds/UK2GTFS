# Match NeTEx fare lines to GTFS routes

Joins each parsed NeTEx fare object to the routes it gives fares for.
NeTEx and GTFS share no route identifier, so the match uses the
operator, the public line number and the stops. The ways to match, best
first, are given in \`match_type\`:

- operator and line:

  The National Operator Code and the line number are the same. Codes are
  taken from \`agency_noc\` in \`agency\` where the GTFS has it,
  otherwise from \`agency_id\`.

- operator and similar line:

  As above, but the line number is written differently ("061" and "61",
  "x1" and "X1").

- operator-wide fare:

  Only with \`operator_wide = TRUE\`: a single or return that names no
  line, for a route of that operator which has no such ticket of its
  own, and has nearly all its stops in the area of the fare.

- line and stops:

  The operator differs, but the line number is the same and the fares
  cover at least \`min_overlap\` of the stops of a route that has no
  other match. This finds lines whose fares are published under the code
  of a sister company.

- line only:

  Only for a GTFS without \`trips\` and \`stop_times\`: the line number
  is the same, only one operator in the GTFS uses it, and the GTFS has
  no routes of the operator in the fares.

Where the GTFS has \`trips\` and \`stop_times\`, a match always needs at
least one stop in common, as an operator can use one number for lines in
two towns.

## Usage

``` r
netex_match_routes(netex_list, gtfs, operator_wide = FALSE, min_overlap = 0.7)
```

## Arguments

- netex_list:

  list of parsed NeTEx fare objects.

- gtfs:

  a GTFS object (named list) containing at least \`routes\` (with
  \`route_id\`, \`route_short_name\`, \`agency_id\`), and ideally
  \`agency\`, \`trips\` and \`stop_times\`.

- operator_wide:

  logical, should singles and returns that name no line be matched to
  the operator's routes? Default \`FALSE\`, because as well as real flat
  fares these include excess fares, donations and staff discounts that
  operators label as adult singles. Choose the products you want with
  \[netex_filter_fares()\] first. Passes that name no line are never
  matched.

- min_overlap:

  number from 0 to 1, the share of a route's stops that must be in the
  fares of another operator for a "line and stops" match.

## Value

a data.table with columns \`idx\` (index into \`netex_list\`),
\`operator_noc\`, \`line_public_code\`, \`route_id\`, \`matched\`
(logical), \`match_type\`, \`reason\` (why there is no match, see
\[netex_fares_report()\]), \`other_operator\` (who runs the line, where
the reason is that another operator does), and the attributes of the
product. A file has one row for each route it matches, so can have
several. A line in a file that matches nothing has one row, with
\`route_id = NA\`.
