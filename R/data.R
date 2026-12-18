#' @title Simulated School Locations
#'
#' @description Synthetic point locations for the 24 simulated schools in
#'   `imuGAP::locations_sim`, spread across three simulated counties (Scruggs,
#'   Simone, Watson). We place each school at a random point inside a Census
#'   Block Group of its county, chosen in proportion to school-age population, so
#'   the locations do not correspond to real schools.
#'
#' @format An `sf` data frame with 24 features and 3 fields:
#' \describe{
#'   \item{id}{school name, matching `imuGAP::locations_sim$loc_id`.}
#'   \item{county}{simulated county name ('Scruggs', 'Simone', or 'Watson').}
#'   \item{school_type}{institutional type ('Public', 'Private', or 'Charter').}
#'   \item{geometry}{`sfc_POINT` geometry in WGS 84 (EPSG:4326).}
#' }
#'
#' @source Simulated; see `data-raw/geo_schools_data.R`.
#' @examples
#' data(geo_schools_sim)
#' head(geo_schools_sim)
#' @name geo_schools_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Simulated Census Block Group Boundaries
#'
#' @description Polygon geometries for 113 Census Block Groups (CBGs) across the
#'   three simulated counties (Scruggs, Simone, Watson). We use these as target
#'   spatial units when allocating coverage from schools.
#'
#' @format An `sf` data frame with 113 features and 4 fields:
#' \describe{
#'   \item{id}{12-digit Census Block Group GEOID.}
#'   \item{county}{simulated county name ('Scruggs', 'Simone', or 'Watson').}
#'   \item{ALAND}{land area in square meters.}
#'   \item{AWATER}{water area in square meters.}
#'   \item{geometry}{`sfc_MULTIPOLYGON` geometry in NAD83 / North Carolina
#'     State Plane (EPSG:32119), a projected CRS in metres.}
#' }
#'
#' @source Geometries from US Census Bureau 2024 American Community Survey
#'   block groups via `tidycensus`, relabeled with simulated county names; see
#'   `data-raw/cbgs_data.R`.
#' @examples
#' data(geo_cbgs_sim)
#' head(geo_cbgs_sim)
#' @name geo_cbgs_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Simulated Child Populations by Census Block Group and Age Band
#'
#' @description Child population counts for each Census Block Group in
#'   [geo_cbgs_sim], split into age bands from birth through age 17 so examples
#'   can work with mixed-age populations.
#'
#' @format A `data.table` with 452 rows (113 block groups by 4 age bands) and 5
#'   fields:
#' \describe{
#'   \item{id}{Census Block Group GEOID, matching `geo_cbgs_sim$id`.}
#'   \item{county}{simulated county name ('Scruggs', 'Simone', or 'Watson').}
#'   \item{age_min}{integer lower bound of the age band, in years (inclusive).}
#'   \item{age_max}{integer upper bound of the age band, in years (exclusive),
#'     so the band for ages 5 to 9 has `age_max = 10`.}
#'   \item{population}{numeric population count in the age band.}
#' }
#'
#' @source US Census Bureau 2024 American Community Survey 5-year estimates,
#'   table B01001 (sex by age), via `tidycensus`; see `data-raw/cbgs_data.R`.
#' @examples
#' data(populations_cbgs_sim)
#' head(populations_cbgs_sim)
#' @name populations_cbgs_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Simulated ZIP Code Tabulation Area Boundaries
#'
#' @description Polygon geometries for 28 ZIP Code Tabulation Areas (ZCTAs)
#'   across the three simulated counties (Scruggs, Simone, Watson). ZCTAs are
#'   the Census Bureau's area approximations of USPS ZIP codes, built from census
#'   blocks. We use them as an alternative, coarser set of target spatial units
#'   to the Census Block Groups in [geo_cbgs_sim].
#'
#'   ZCTAs do not nest within counties. We keep every ZCTA with any land in the
#'   three counties, so the ZCTAs cover the counties completely, and assign each
#'   to whichever of the three counties holds the largest share of its land
#'   area. Several ZCTAs therefore extend past the county boundaries, some of
#'   them mostly outside.
#'
#' @format An `sf` data frame with 28 features and 4 fields:
#' \describe{
#'   \item{id}{5-digit ZCTA code.}
#'   \item{county}{simulated name of the study county holding the most of the
#'     ZCTA's land ('Scruggs', 'Simone', or 'Watson').}
#'   \item{ALAND}{land area in square meters.}
#'   \item{AWATER}{water area in square meters.}
#'   \item{geometry}{`sfc_MULTIPOLYGON` geometry in NAD83 / North Carolina
#'     State Plane (EPSG:32119), a projected CRS in metres.}
#' }
#'
#' @source Geometries from the US Census Bureau 2020 cartographic boundary ZCTA
#'   file via `tigris`; county assignments from the Census Bureau 2020
#'   ZCTA-to-county relationship file, relabeled with simulated county names;
#'   see `data-raw/zctas_data.R`.
#' @examples
#' data(geo_zctas_sim)
#' head(geo_zctas_sim)
#' @name geo_zctas_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Simulated Child Populations by ZIP Code Tabulation Area and Age Band
#'
#' @description Child population counts for each ZIP Code Tabulation Area in
#'   [geo_zctas_sim], split into age bands from birth through age 17 so examples
#'   can work with mixed-age populations. Counts cover each whole ZCTA, including
#'   any part outside the three counties.
#'
#' @format A `data.table` with 112 rows (28 ZCTAs by 4 age bands) and 5 fields:
#' \describe{
#'   \item{id}{5-digit ZCTA code, matching `geo_zctas_sim$id`.}
#'   \item{county}{simulated county name ('Scruggs', 'Simone', or 'Watson').}
#'   \item{age_min}{integer lower bound of the age band, in years (inclusive).}
#'   \item{age_max}{integer upper bound of the age band, in years (exclusive),
#'     so the band for ages 5 to 9 has `age_max = 10`.}
#'   \item{population}{numeric population count in the age band.}
#' }
#'
#' @source US Census Bureau 2024 American Community Survey 5-year estimates,
#'   table B01001 (sex by age), via `tidycensus`; see `data-raw/zctas_data.R`.
#' @examples
#' data(populations_zctas_sim)
#' head(populations_zctas_sim)
#' @name populations_zctas_sim
#' @docType data
#' @keywords datasets
NULL
