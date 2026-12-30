# Reduce file size of a GTFS object

Reduce file size of a GTFS object

## Usage

``` r
gtfs_compress(gtfs)
```

## Arguments

- gtfs:

  a gtfs object

## Value

a gtfs object

## Details

by default UK2GTFS tries to preserve id numbers during the conversion
process to allow back comparisons to the original files, e.g.
\`transxchange2gtfs()\` retains stop ids from the NAPTAN. However this
means files sizes are increased. This function replaces ids with
integers and thus reduces the size of the gtfs file.

All tables and columns that reference the rewritten ids are updated
together: \* \`stop_id\` in \`stops\` (including \`parent_station\`),
\`stop_times\`, \`transfers\` (\`from_stop_id\`, \`to_stop_id\`),
\`pathways\` (\`from_stop_id\`, \`to_stop_id\`), \`stop_areas\`, and
\`translations\`; \* \`trip_id\` in \`trips\`, \`stop_times\`,
\`frequencies\`, \`transfers\` (\`from_trip_id\`, \`to_trip_id\`),
\`attributions\`, and \`translations\`; \* \`route_id\` in \`routes\`,
\`trips\`, \`transfers\` (\`from_route_id\`, \`to_route_id\`),
\`fare_rules\`, \`route_networks\`, \`attributions\`, and
\`translations\`; \* \`service_id\` in \`calendar\`, \`calendar_dates\`,
\`trips\`, \`timeframes\`, and \`translations\`; \* \`shape_id\` in
\`shapes\`, \`trips\`, and \`translations\`.

Rows referencing an id that does not exist in the parent table are
dropped (while blank/NA optional foreign keys, such as
\`stops\$parent_station\`, \`trips\$shape_id\`, or
\`fare_rules\$route_id\`, are preserved). All other optional tables
(such as \`agency\`, \`feed_info\`, \`levels\`, \`areas\`, \`networks\`,
\`fare_attributes\`, and GTFS Fares v2 tables) are preserved.
