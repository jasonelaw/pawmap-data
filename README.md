
<!-- README.md is generated from README.Rmd. Please edit that file -->

# pawmap-data

This repository contains data releases from the City of Portland’s
[Portland Area Watershed Monitoring and Assessment
Program](https://www.portland.gov/bes/protecting-rivers-streams/watershed-monitoring/portland-area-watershed-monitoring-and).
Data packages in the form of a zip file containing PAWMAP data are
available from
[releases](https://github.com/jasonelaw/pawmap-data/releases). An R
package that contains functionality which may help with using this data
is available [here](https://github.com/jasonelaw/pawmap).

Currently, the data released in the .zip file contains:

- **layers.gpkg**: a [GeoPackage](https://www.geopackage.org/) with
  layers:
  - **catchment**: A polygon layer of the smallest named polygons in
    Portland, nested within subwatershed and watershed layers below
  - **subwatershed**: A polygon layer used for small area estimates and
    contains ~3-5 monitoring locations per watershed
  - **forestpark**:
  - **strata**
  - **watershed**
  - **stream**
  - **master_sample**
  - **locations**
- **population_totals.csv**: A table of stream lengths (km) broken down
  by watershed, subwatershed, whether the stream is within Forest Park,
  and flow duration. Flow duration is estimated based on reconnaissance
  of randomly sampled canididate sites and the table includes confidence
  intervals on the estimated stream length. Also included is the total
  mapped stream length by watershed, subwatershed, and within Forest
  Park which are exact lengths based on GIS data used to randomly sample
  monitoring locations. These totals are used to post-stratify
  monitoring locations for survey analysis.
- **events.csv**: A table of sampling events at each site for each type
  of monitoring activity. Some activities occur on the same visit and/or
  concurrently. For example, a habitat survey may be conducted at the
  same time a water quality sample is collected.
- **water_quality.csv**: A table of results of water quality samples
  collected from streams.
- **water_quality_criteria.csv**: A table of water quality criteria for
  each water quality sample result. Multiple critieria may apply to each
  result. Some criteria are fixed for all results (e.g., E. coli) while
  other criteria vary based on the measured value of other water quality
  criteria (e.g., copper and ammonia). For the former, the sample_code
  is missing while for the latter, there is a separate criteria value
  for each sample_code value.
- **avian_fixed.csv**: Fixed distance avian point survey results
- **avian_distance.csv**: Distance sampling based avian point count
  survey results
- **avian_traits.csv**: A table of avian species traits used to compute
  avian metrics
- **avian_bii.csv**: A table of biological integrity index values for
  the avian community at each sampling location. These indices are used
  as biological indicators of the riparian habitat health at each
  monitoring location.
