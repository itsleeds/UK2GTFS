# UK2GTFS

[![Coverage
Status](https://img.shields.io/codecov/c/github/itsleeds/UK2GTFS/master.svg)](https://app.codecov.io/gh/itsleeds/UK2GTFS)

UK2GTFS is an R package to convert and work with train, tram, bus,
ferry, and metro timetable data from the unfriendly and difficult to use
formats used in the UK to the easy to use
[GTFS](https://developers.google.com/transit/gtfs/) format. The main
purpose of developing the package is to support using
[OpenTripPlanner](https://github.com/ropensci/opentripplanner) in the
UK.

**Example results are published as [GitHub
releases](https://github.com/ITSLeeds/UK2GTFS/releases) these come with
no guarantee of quality.**

## Introduction

The UK has two main sources of public transport timetable data
[**Traveline**](https://www.travelinedata.org.uk/) publishes data on
buses and light rail and [**National
Rail**](https://opendata.nationalrail.co.uk/) publishes data on heavy
rail. Each uses a data format that is unique to that organisation and
both formats are old and difficult to use. Many countries have adopted
the [GTFS](https://developers.google.com/transit/gtfs/) format which was
developed by Google as a simple standard for publishing timetable data.
Due to the wide-spread adoption of GTFS many useful tools have been
developed that accept GTFS files as inputs. This package is intended to
make the conversion of UK data to the GTFS format simple and easy.

**Update November 2020**

The [Open Bus Data Service](https://data.bus-data.dft.gov.uk/downloads/)
now offers a national GTFS download option based on [ITO
World’s](https://www.itoworld.com) TransXchange to GTFS converter. These
include bus and light rail but not heavy rail timetables. For non-expert
users it will probably be easier to download these files. However this
packages is still being maintained to support conversion of historical
files, and because the conversion of TransXchange to GTFS is open to
interpretation and having alternative converters is useful.

## Capabilities - why we need another package

There are a number of pre-existing options for converting data to GTFS.
This package aims to go beyond basic conversion by providing a range of
additional functionality:

1.  Data conversion
    - Conversion of TransXchange to GTFS
    - Conversion of CIF files to GTFS, optionally with route shapes
      (`shapes.txt`) built by routing services over a map of the UK rail
      network (`atoc2gtfs(shapes = TRUE)`)
    - Conversion of fares data to GTFS (v1 and Fares v2): BODS NeTEx
      fares for buses, and the National Rail fares feed for heavy rail
    - reading of TransXchange and CIF files is also supported, although
      some parts which are not required for GTFS conversion are only
      partially supported.
2.  Data cleaning, the raw data often contains clear errors, the package
    does not blindly convert but also corrects some known errors
    - Improved locations of tiplocs - used to locate features on the
      heavy rail network
    - Add bus stops missing in the NAPTAN
    - Correction of spelling errors
    - Removal of on-demand bus services (GTFS does not support services
      that are on-demand)
3.  Data polishing
    - Support of journeys past midnight
4.  GTFS tools, functions for working with GTFS data
    - Reading / Writing
      ([`gtfs_read()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_read.md),
      [`gtfs_write()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_write.md))
    - Cleaning
      ([`gtfs_clean()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clean.md),
      [`gtfs_force_valid()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_force_valid.md),
      [`gtfs_fast_trips()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_fast_trips.md))
    - Compression
      ([`gtfs_compress()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_compress.md))
    - Validation
      ([`gtfs_validate_internal()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_validate_internal.md)) -
      checks required tables and columns, duplicated ids, referential
      integrity, enum and date/time values, and time/calendar logic
      across the whole feed including shapes, frequencies, transfers and
      fare tables
    - Subsetting
      ([`gtfs_clip()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_clip.md),
      [`gtfs_trim_dates()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trim_dates.md),
      [`gtfs_split()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_split.md))
      and merging
      ([`gtfs_merge()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_merge.md)) -
      subsetting keeps the optional tables (shapes, frequencies,
      transfers, fares) consistent with the subset feed
    - Analysis
      ([`gtfs_stop_frequency()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_stop_frequency.md),
      [`gtfs_trips_per_zone()`](https://itsleeds.github.io/UK2GTFS/reference/gtfs_trips_per_zone.md)),
      including frequency-based services (`frequencies.txt`)

## Installation

Install the package with **remotes** as follows:

``` r

install.packages("remotes") # If you do not already have the remotes package
remotes::install_github("ITSleeds/UK2GTFS")
library(UK2GTFS)
```

## Use

You can find [full documentation for the
package](https://itsleeds.github.io/UK2GTFS/), including a list of
[functions](https://itsleeds.github.io/UK2GTFS/reference/index.html) and
more detail on converting
[TransXchange](https://itsleeds.github.io/UK2GTFS/articles/transxchange.html)
and [ATOC CIF](https://itsleeds.github.io/UK2GTFS/articles/ATOC.html).

## Package Status

This package is a work in progress and comes with no guarantees. It can
convert train, bus, tram, metro and ferry timetables to GTFS, add fares
(rail and bus) and rail route shapes, and provides a toolkit for
cleaning, validating, subsetting and analysing GTFS feeds. See
[NEWS.md](https://itsleeds.github.io/UK2GTFS/NEWS.md) for recent
changes. Conversion occasionally fails on specific files.

Please report failed conversions as GitHub
[Issues](https://github.com/itsleeds/uk2gtfs/issues)
