
<!-- README.md is generated from README.Rmd. Please edit that file -->

# pawmap-data

This repository contains data releases from the City of Portland’s
[Portland Area Watershed Monitoring and Assessment
Program](https://www.portland.gov/bes/protecting-rivers-streams/watershed-monitoring/portland-area-watershed-monitoring-and).
Data releases are available in
[releases](https://github.com/jasonelaw/pawmap-data/releases). Each
release currenly contains a [Data Package](https://datapackage.org), a
[GeoPackage](https://www.geopackage.org/), and two binary formats for
use with [R](https://www.r-project.org).

The Data Package release is a zip file containing csv files and a
metadata file (`datapackage.json`). Spatial data geometries are stored
in Well Known Text within the csv files. The [https://datapackage.org]()
documentation contains more information on the format, including details
on metadata and tools to work with the package.

The GeoPackage release contains a single, zipped SQLite database that
conforms to the GeoPackage standard. Currently, a minimum of metadata is
written to the file. Non-spatial data is stored as attribute tables.
This format is suitable for use with GIS systems or for using SQL to
access the data.

An R package that contains functionality which may help with using this
data is available [here](https://github.com/jasonelaw/pawmap).

The PAWMAP program uses a sample survey approach to collect data on
streams in Portland. The target population for the survey is any stream
with at least intermittent flow duration. Things like ditches, culverts,
etc are not part of the target population. The survey is a two-phase
random sample. A spatially balanced random sample of monitoring
locations on the streams is selected. These locations are then assessed
to determine whether they represent streams and, if so, their flow
duration. Man made ditches, ephemeral streams, or mapped streams that do
not represent streams are not sampled. A stratified sample of
intermittent and perennial streams with intermittent streams further
divided into a stratum within and outside of Forest Park.

Currently, the data released in the .zip file contains these data
tables:

- **catchment**: A polygon layer of the smallest named polygons in
  Portland, nested within subwatershed and watershed layers below
- **subwatershed**:
- **forestpark**: A polygon layer used to stratify intermittent sites so
  that less effort is allocated to streams within Forest Park,
  Washington Park, and nearby protected areas.
- **strata**: A polygon layer used for sample strata and
  post-stratification of the survey locations.
- **watershed**: A polygon layer used for small area estimates and
  contains ~3-5 monitoring locations per watershed
- **stream**: The stream layer that serves as the sample frame for the
  survey.
- **master_sample**: The first phase, spatially balanced random sample
  of monitoring locations
- **locations**: A table of all monitoring locations surveyed.
- **population_totals**: A table of stream lengths (km) broken down by
  watershed, subwatershed, whether the stream is within Forest Park, and
  flow duration. Flow duration is estimated based on reconnaissance of
  randomly sampled canididate sites and the table includes confidence
  intervals on the estimated stream length. Also included is the total
  mapped stream length by watershed, subwatershed, and within Forest
  Park which are exact lengths based on GIS data used to randomly sample
  monitoring locations. These totals are used to post-stratify
  monitoring locations for survey analysis.
- **events**: A table of sampling events at each site for each type of
  monitoring activity. Some activities occur on the same visit and/or
  concurrently. For example, a habitat survey may be conducted at the
  same time a water quality sample is collected.
- **water_quality**: A table of results of water quality samples
  collected from streams.
- **water_quality_criteria**: A table of water quality criteria for each
  water quality sample result. Multiple critieria may apply to each
  result. Some criteria are fixed for all results (e.g., E. coli) while
  other criteria vary based on the measured value of other water quality
  criteria (e.g., copper and ammonia). For the former, the sample_code
  is missing while for the latter, there is a separate criteria value
  for each sample_code value.
- **avian_fixed**: Fixed distance avian point survey results
- **avian_distance**: Distance sampling based avian point count survey
  results
- **avian_traits**: A table of avian species traits used to compute
  avian metrics
- **avian_bii**: A table of biological integrity index values for the
  avian community at each sampling location. These indices are used as
  biological indicators of the riparian habitat health at each
  monitoring location.

Fish, macroinvertebrate, and stream habitat data is not currently
available, but it will be available in future releases.
