##' ONI -- Oceanographic Niño Index
##'
##' The Oceanic Niño Index is a monthly index which is one measure of the El
##' Niño-Southern Oscillation.
##'
##' NOTE (2nd March 2026). Now we are in 2026, there is a new 30-year baseline
##' period available for calculating anomalies, from 1995-2025. This is now used
##' for all all years from 2010 onwards; hence such values will have changed from previous versions of
##' pacea. See below for more details.
##'
##' The Oceanic Niño Index (ONI) is a 3-month running
##' mean of sea surface temperature (SST) anomalies in the Niño 3.4 region
##' (5 deg N to 5 deg S, 120 deg W to 170 deg W) plotted on
##' the centre month. The SST anomalies are calculated based on 30-year base
##' periods that are updated every 5 years, which accounts for global warming
##' and some of the decadal-scale SST variability (as seen in the Pacific
##' Decadal Oscillation index).
##' The ONI is provided by the NOAA’s National Weather
##' Service National Centers for Environmental Prediction CPC:
##' http://www.cpc.ncep.noaa.gov/products/analysis_monitoring/ensostuff/ensoyears.shtml
##'
##'
##' Preceding paragraph adapted from: Ross, T., and Robert, M. (2022). Normal
##' temperatures despite strong cool
##' climate indices and an emerging freshening trend. Pages 23-30 of
##' Boldt, J.L., Joyce, E., Tucker, S., and Gauthier, S. (Eds.). 2022. State of
##' the physical, biological and selected fishery resources of Pacific Canadian
##' marine ecosystems in 2021. Canadian Technical Report of Fisheries and
##' Aquatic Sciences. 3482 vii+242 p.
##'
##' The above website is updated automatically on the first Thursday of each
##' month, and states that:
##'
##' Because of the high frequency filter applied to the
##' ERSSTv5 data, ONI values may change up to two months after
##' the initial "real time" value is posted. Therefore, the most recent ONI
##' values should be considered an estimate.
##' On the site, Warm (red) and cold (blue) periods are based on a threshold of
##' +/- 0.5 deg C for the Oceanic Niño Index (ONI), using a 3-month running mean of
##' ERSST.v5 SST anomalies in the Niño 3.4 region (5 deg N-5 deg S, 120 deg W
##' -170 deg W), based on centered 30-year base periods updated every 5 years.
##' For historical purposes, periods of below and above normal SSTs are colored in
##' blue and red (on the website) when the threshold is met for a minimum of 5
##' consecutive overlapping seasons. The ONI is one measure of the El
##' Niño-Southern Oscillation, and other indices can confirm whether features
##' consistent with a coupled ocean-atmosphere phenomenon accompanied these periods.
##'
##' Also see https://www.ncei.noaa.gov/access/monitoring/enso/sst
##'
##' 2nd March 2026 update: The 'centered 30-year base period updated every 5 years' is somewhat
##' nuanced. The following is based on this 2013 NOAA web article:
##' https://www.climate.gov/news-features/understanding-climate/watching-el-ni%C3%B1o-and-la-ni%C3%B1a-noaa-adapts-global-warming:
##'
##' Each five-year period in the historical record now has its own
##' 30-year average centered on the first year in the period: the years 1950 to
##' 1955 are compared to the 1936-1965 average, for example, while the years
##' 1956-1960 are compared to 1941-1970.
##'
##' For years for which a 30-year period is
##' not available (because the final years have not occurred yet), the
##' the most recently calculated climatology is used.
##'
##' So, for example:
##'
##' 1.	In 2025, the oni values from 2010 onwards would have been based on the
##' climatology from 1990-2020, because the years 1996-2025 would not be
##' available (the full temperatures throughout 2025 would not yet be known),
##' and so 1990-2020 is the last complete 30-year block available that ends in a
##' year that is a multiple of 5 years.
##'
##' 2. In March 2026, when updating pacea, there is a new 30-year block available,
##' 1995-2025. This is a 30-year block centred on 2010, so this is now used
##' as the baseline for all years from 2010-2014.
##'
##' 3. Now that 1995-2025 is the newest 30-year block available, it is also used for
##' all years from 2015 onwards.
##'
##' Thus all oni values from 2010 onwards have changed when updating pacea in
##' March 2026, compared to versions processed in 2025 and earlier. Pre-2010
##' values have not changed because the relevant 30-year averages have not changed.
##' Remember to use `pacea_installed()` to see when you last installed pacea.
##'
##' Ocean temperatures have been increasing. The reason for calculating
##' anomalies with respect to near-in-time 30-year averages, rather than the
##' same 30-year average for the full time series, is described
##' by Mike Halpert at NOAA's Climate Prediction Center:
##'
##' If using one 30-year average for the full time series "we could picture a
##' day not too far in the future when a weak El Niño episode from the past
##' would wind up looking like a weak La Niña episode when compared to the more
##' recent, warmer ocean temperatures."
##'
##' Associated code adapted from code generously shared by Chris Rooper.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month (1 to 12) of value}
##'   \item{val:}{absolute values of three-month averages (preceding, current, and
##'    next month), deg C; note that recent values may change in subsequent
##'   updates -- see details}
##'   \item{anom:}{anomalies based on 30-year base periods that are updated every
##'   5 years, deg C; note that recent values may change in subsequent
##'   updates -- see details}
##'  }
##' @examples
##' \dontrun{
##' oni
##' plot(oni)
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"oni"

##' NPI -- North Pacific Index monthly values
##'
##' The North Pacific index measures interannual to decadal
##' variations in atmospheric circulation across the North Pacific.
##'
##' The North Pacific Index (NPI) is the area-weighted sea level
##' pressure over the region 30 deg N to 65 deg N, 160 deg E to 140 deg W. The
##' dominant atmosphere-ocean relation in the North Pacific is one where
##' atmospheric changes lead changes in sea surface temperatures (SST) by one to two
##' months. However, strong ties exist with events in the tropical Pacific, with
##' changes in tropical Pacific SSTs leading SSTs in the north Pacific by three
##' months. Taken from
##' ##' https://climatedataguide.ucar.edu/climate-data/north-pacific-np-index-trenberth-and-hurrell-monthly-and-winter
##'
##' Key reference is Trenberth and Hurrell (1994): Decadal atmosphere-ocean
##' variations in the Pacific, Climate Dynamics 9:303-319. Above website suggest
##' to reference the data as:
##' North Pacifi Index Data provided by the Climate Analysis Section, NCAR,
##' Boulder, USA, Trenberth and Hurrell (1994). Updated Regularly. Accessed DD
##' Month YYYY (you can check the date that
##' `npi_annual.rda` or `npi_monthly.rda` was last saved in pacea at
##'  https://github.com/pbs-assess/pacea/tree/main/data).
##'
##' `npi_monthly` contains monthly absolute values. Annual average winter values
##' and anomalies are in `npi_annual`.
##'
##' Ross and Robert (2022; see `?oni` for reference): The NPI is a useful
##' indicator of the intensity and real extent of the Aleutian Low Pressure
##' system. The NPI was generally positive from 1950 to 1976, and generally
##' negative (red) from 1977 to 2008; a change than can be attributed to the
##' strengthening of the Aleutian Low Pressure system after 1977. From 2008 to
##' 2021, the NPI was mostly positive, due to weaker Aleutian
##' Lows. The NPI anomaly, plotted in Figure 7-2 of Ross and Robert (2022),
##' was calculated from the NPI by removing the 1950-2018 mean.
##'
##' Associated code adapted from code generously shared by Chris Rooper.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month (1 to 12) of value}
##'   \item{val:}{absolute monthly value (average?), hPa, with an `NA` for
##'   December 1944}
##'  }
##'
##' @examples
##' \dontrun{
##' npi_monthly
##' plot(npi_annual)
##' plot(npi_monthly,
##'   value = "value",    # plot the absolute value as no anomaly defined
##'   style = "plain",    # plot a plain line, not the red-blue style
##'   ylab = "North Pacific Index (absolute, hPa)") # Refine label
##' }
##'
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"npi_monthly"

##' NPI -- North Pacific Index annual values and anomalies
##'
##' The North Pacific index measures interannual to decadal
##' variations in atmospheric circulation across the North Pacific.
##'
##' See `?npi_monthly` for details.
##'
##' `npi_annual` contains annual average winter values and anomalies.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{val:}{absolute average winter value, hPa. The value for year $N$
##'   refers to an average of the values in November  $N-1$, December $N-1$, and
##'   January, February, and March for year $N$. For example, the 1999 annual
##'   value contains the average of November and December 1998 and January,
##'   February, and March 1999. Hence there is an `NA` for 1899 as no monthly
##'   data for 1898.}
##'   \item{anom:}{anomalies of the annual winter values compared to the 1925-1989 mean
##'   of 1008.9 hPa, again with an `NA` for 1899 TODO check.}
##' }
##' @examples
##' \dontrun{
##' npi_annual
##' plot(npi_annual)
##' }
##'
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"npi_annual"


##' Year-month stamp of last downloaded `npi_monthly` file; not needed by users.
##'
##' Used in `data-raw/coastwide-indices/coastwide-indices.R` because each updated index is given a
##' new website address.
##'
##' @format character string
##' @author Andrew Edwards
##' @source Generated and used in `data-raw/coastwide-indices/coastwide-indices.R`.
"last_npi_monthly"

##' Year-month stamp of last downloaded `npi_annual` file; not needed by users.
##'
##' Used in `data-raw/coastwide-indices/coastwide-indices.R` because each updated index is given a
##' new website address.
##'
##' @format character string
##' @author Andrew Edwards
##' @source Generated and used in `data-raw/coastwide-indices/coastwide-indices.R`.
"last_npi_annual"

##' PDO -- Pacific Decadal Oscillation
##'
##' The Pacific Decadal Oscillation is a monthly index which is a long-lived El
##' Niño-like pattern of Pacific climate variability.
##'
##' Adapted from http://research.jisao.washington.edu/pdo/
##' The Pacific Decadal Oscillation (PDO) is a long-lived El Niño-like pattern
##' of Pacific climate variability. While the two climate oscillations have
##' similar spatial climate fingerprints, they have very different behavior in
##' time. Fisheries scientist Steven Hare coined the term PDO
##' in 1996 while researching connections between Alaska
##' salmon production cycles and Pacific climate.
##'
##' Two main characteristics distinguish PDO from El
##' Niño/Southern Oscillation (ENSO): first, 20th century PDO "events" persisted
##' for 20-to-30 years, while typical ENSO events persisted for 6 to 18 months;
##' second, the climatic fingerprints of the PDO are most visible in the North
##' Pacific/North American sector, while secondary signatures exist in the
##' tropics, whereas the opposite is true for ENSO. Several independent studies find
##' evidence for just two full PDO cycles in the past century: "cool" PDO
##' regimes prevailed from 1890-1924 and again from 1947-1976, while "warm" PDO
##' regimes dominated from 1925-1946 and from 1977 through (at least) the
##' mid-1990's. Shoshiro Minobe  has shown that 20th century PDO fluctuations
##' were most energetic in two general periodicities, one from 15-to-25 years,
##' and the other from 50-to-70 years.
##'
##' Major changes in northeast Pacific marine ecosystems have been correlated
##' with phase changes in the PDO; warm eras have seen enhanced coastal ocean
##' biological productivity in Alaska and inhibited productivity off the west
##' coast of the contiguous United States, while cold PDO eras have seen the
##' opposite north-south pattern of marine ecosystem productivity.
##'
##' Causes for the PDO are not currently known. Likewise, the potential
##' predictability for this climate oscillation are not known. Some climate
##' simulation models produce PDO-like oscillations, although often for different
##' reasons. The mechanisms giving rise to PDO will determine whether skillful
##' decades-long PDO climate predictions are possible. For example, if PDO arises
##' from air-sea interactions that require 10 year ocean adjustment times, then
##' aspects of the phenomenon will (in theory) be predictable at lead times of up to
##' 10 years. Even in the absence of a theoretical understanding, PDO climate
##' information improves season-to-season and year-to-year climate forecasts for
##' North America because of its strong tendency for multi-season and multi-year
##' persistence. From a societal impacts perspective, recognition of PDO is
##' important because it shows that "normal" climate conditions can vary over time
##' periods comparable to the length of a human's lifetime .
##'
##' https://www.ncei.noaa.gov/access/monitoring/pdo/
##' The NCEI (NOAA's National Centers for Environmental Information) PDO index
##' (used in pacea) is based on NOAA's extended reconstruction of
##' SSTs (ERSST Version 5). It is constructed by regressing the ERSST anomalies
##' against the Mantua PDO index for their overlap period, to compute a PDO
##' regression map for the North Pacific ERSST anomalies. The ERSST anomalies
##' are then projected onto that map to compute the NCEI index. The NCEI PDO
##' index closely follows the Mantua PDO index.
##'
##' Good explanation (and see figures) from https://www.worldclimateservice.com/2021/09/01/pacific-decadal-oscillation/
##' The Pacific Decadal Oscillation is a sea surface temperature (SST) climate
##' cycle (or teleconnection) describing sea surface temperature anomalies over
##' the Northeastern Pacific Ocean. The PDO can influence the weather conditions
##' across North America with characteristic patterns occurring at different
##' times of the year.
##' The PDO oscillates between positive and negative phases. The positive phase
##' is characterized by cool SSTs north of Hawaii and warmer than normal sea
##' surface temperatures along the western coast of North America (their Figure
##' 1). The negative phase is a mirror image with warm surface waters in the
##' Central North Pacific and cooler than normal waters along the western coast
##' of North America (their Figure 2).
##'
##' Also, from https://en.wikipedia.org/wiki/Pacific_decadal_oscillation :
##' Over the past century, the amplitude of this climate pattern has varied
##' irregularly at interannual-to-interdecadal time scales (meaning time periods
##' of a few years to as much as time periods of multiple decades). There is
##' evidence of reversals in the prevailing polarity (meaning changes in cool
##' surface waters versus warm surface waters within the region) of the
##' oscillation occurring around 1925, 1947, and 1977; the last two reversals
##' corresponded with dramatic shifts in salmon production regimes in the North
##' Pacific Ocean. This climate pattern also affects coastal sea and continental
##' surface air temperatures from Alaska to California. A PDO 'signal' has been
##' reconstructed as far back as 1661 through tree-ring chronologies in the Baja
##' California area.
##'
##' Associated code adapted from code generously shared by Chris Rooper.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month (1 to 12) of value}
##'   \item{anom:}{anomaly calculated as the leading empirical orthogonal
##'   function of monthly sea surface temperature anomalies over the North
##'   Pacific (poleward of 20 deg N) after the global average sea surface
##'   temperature has been removed. Note that the final value seems amenable to
##'   being recomputed when the time series is extended with further values
##'   (i.e. when we update pacea).}
##' }
##' @examples
##' \dontrun{
##' pdo
##' plot(pdo)
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"pdo"

##' NPGO -- North Pacific Gyre Oscillation
##'
##' The North Pacific Gyre Oscillation (NPGO) is a climate pattern that
##' is significantly correlated with fluctuations of salinity, nutrients, and chlorophyll-a
##' in long-term observations in the California Current (CalCOFI) and Gulf of
##' Alaska (Line P).
##'
##' Adapted from http://www.o3d.org/npgo/
##' The NPGO emerges
##' as the second dominant mode of sea-surface height variability in the
##' Northeast Pacific. The term NPGO is used because fluctuations reflect
##' changes in the intensity of the central and eastern branches of the North
##' Pacific gyre circulations as evident from the NPGO sea-surface height
##' anomalies. Fluctuations in the NPGO are driven by regional and basin-scale
##' variations in wind-driven upwelling and horizontal advection -- the
##' fundamental processes controlling salinity and nutrient
##' concentrations. Nutrient fluctuations drive concomitant changes in
##' phytoplankton concentrations, and may force similar variability in higher
##' trophic levels. The NPGO thus provides a strong indicator of fluctuations in
##' the mechanisms driving planktonic ecosystem dynamics.
##'
##' Key reference is Di Lorenzo et al. (2008): North Pacific Gyre Oscillation
##' links ocean climate and ecosystem change. Geophysical Research Letters, 35:
##' L08607. doi:10.1029/2007GL032838
##'
##' Associated code adapted from code generously shared by Chris Rooper.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month (1 to 12) of value}
##'   \item{anomaly:}{calculated as the second dominant mode of sea-surface height
##'   anomaly over the Northeast Pacific (180 deg W to 100 deg W, 25 deg N to 62
##'   deg N), and then maybe converted to standard deviation units as in Figure
##'   1 of Di Lorenzo et al. (2008), though the numbers do not exactly match
##'   that figure (and come from Di Lorenzo's website, which
##'   notes that values after 2004 were updated. This might be why
##'   numbers do not seem to quite agree.}
##' }
##' @examples
##' \dontrun{
##' npgo
##' plot(npgo)
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"npgo"

##' ENSO MEI -- Multivariate ENSO Index
##'
##' The Multivariate ENSO (El Niño-Southern Oscillation) Index
##' combines both oceanic and atmospheric variables, to an assessment of ENSO in
##' in a single index.
##'
##' NOTE (2nd March 2026; see ther notes below for context): on NOAA's PSL
##' website given below it now states that
##' "As the JRA55 has been discontinued we were able to calculate the MEI V2
##' index using the JRA3Q Reanalysys dataset. The spatial resolution is 1.5x1.5
##' and all other calulation details are the same. The correlation between the
##' JRA55 version and the JRA3Q version is .998."
##' This is presumably the reason why five early values of mei anomaly changed
##' when updating pacea, but the changes were only by 0.01. Likely not of
##' significance, but in case any analyses based on mei change slightly after a
##' pacea update this is likely why.
##'
##' NOTE (22th April 2024): on NOAA's PSL website given below it states: "The
##' input OLR dataset is delayed at the source. We will update the index when
##' it's available. The source dataset (JRA-55) for the MEI V2 has been
##' discontinued by the Japanese Meteorological Agency as of January 2024. We
##' have switched to using the JRA3Q reanalysis which yields very similar
##' results." The whole time series looks to be affected, but we have not looked
##' into whether it has reverted to the original `mei` that was in earlier
##' version of `pacea`, because of the following note. Andy can dig into this if
##' you need.
##'
##' NOTE (13th Dec 2023): on NOAA's PSL website given below it was noted that there was an
##' issue with one of the data sources for calculating the MEI and the values
##' were therefore recalculated on 13th Dec 2023. These are now used in `pacea`, and means
##' that `mei` in versions of `pacea` installed before 21st Dec 2023 will have
##' the old incorrect values. The whole time series looks to have been affected.
##'
##' The bi-monthly Multivariate ENSO index (MEI.v2) is the time series of the
##' leading combined Empirical Orthogonal Function (EOF) of five different
##' variables:
##' \itemize{
##'   \item{sea level pressure (SLP)}
##'   \item{sea surface temperature (SST)}
##'   \item{zonal components of the surface wind}
##'   \item{meridional components of the surface wind}
##'   \item{outgoing longwave radiation (OLR)}
##' }
##' These are calculated  over the tropical Pacific basin (30 deg S to 30 deg N and
##' 100 deg E to 70 deg W). The EOFs are calculated for 12 overlapping
##' bi-monthly "seasons" (Dec-Jan, Jan-Feb, Feb-Mar, ..., Nov-Dec) in order to
##' take into account ENSO's seasonality, and reduce effects of higher frequency
##' intraseasonal variability.
##'
##' Key features of composite positive MEI events (warm, El Niño) include:
##' \itemize{
##' \item{anomalously warm SSTs across the east-central equatorial Pacific}
##' \item{anomalously high SLP over Indonesia and the western tropical Pacific}
##' \item{anomalously low SLP over the eastern tropical Pacific}
##' \item{reduction or reversal of tropical Pacific easterly winds (trade winds)}
##' \item{suppressed tropical convection(positive OLR) over Indonesia and
##' the Western Pacific}
##' \item{enhanced convection (negative OLR) over the central Pacific}
##' }
##' Key features of composite negative
##' MEI events (cold, La Niña) are of mostly opposite phase. For any
##' single El Niño or La Niña situation, the atmospheric articulations may
##' depart from this canonical view.
##'
##' The above description is adapted from NOAA's Physical Sciences Laboratory
##' website https://www.psl.noaa.gov/enso/mei/, which has more details and
##' references(and is
##' where the values come from). The data on that website are updated on the
##' 10th of each month (if source data are available). Warm and cold thresholds
##' are considered as being +0.5 (warm) and -0.5 (cold) away from 0. Values are
##' calculated for overlapping two-month `seasons', with, for example, February
##' 2023 in `pacea` representing the January-February calculation.
##'
##' Associated code adapted from code generously shared by Chris Rooper.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month (1 to 12) of value, representing the two-month
##'   calculation covering the given month and the preceding month (i.e. month 2
##'   in year 2023 represents the January-February 2023 value)}
##'   \item{anomaly:}{anomalies based on a reference period of 1980-2018}
##'  }
##' @examples
##' \dontrun{
##' mei
##' plot(mei)
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"mei"

##' AO - Arctic Oscillation
##'
##' The Arctic Oscillation (AO) is a back-and-forth shifting of atmospheric
##' pressure between the Arctic and the mid-latitudes of the North Pacific and
##' North Atlantic.
##'
##' The most obvious reflection of the phase of the AO is the
##' north-to-south location of the storm-steering, mid-latitude jet
##' stream. Thus, the AO can have a strong influence on weather and climate in
##' major population centers in North America, Europe, and Asia, especially
##' during winter.

##' A strongly positive AO is characterized by lower-than-average air pressure
##' over the Arctic paired with higher-than-average pressure over the northern
##' Pacific and Atlantic Oceans. The jet stream is farther north than average
##' under these conditions, and storms can be shifted northward of their usual
##' paths. Thus, the mid-latitudes of North America, Europe, Siberia, and East
##' Asia generally see fewer cold air outbreaks than usual during the positive
##' phase of the AO.
##'
##' Conversely, AO's negative phase has higher-than-average air pressure over
##' the Arctic region and lower-than-average pressure over the northern Pacific
##' and Atlantic Oceans. The jet stream shifts toward the equator under these
##' conditions, so the globe-encircling river of air is south of its average
##' position. Consequently, locations in the mid-latitudes are more likely to
##' experience outbreaks of frigid, polar air during winters when the AO is
##' negative. In New England, for example, higher frequencies of coastal storms
##' known as "Nor'easters" are linked to AO's negative phase.
##'
##' Above adapted from
##' https://www.climate.gov/news-features/understanding-climate/climate-variability-arctic-oscillation
##'
##' Also see
##' https://www.cpc.ncep.noaa.gov/products/precip/CWlink/daily_ao_index/ao.shtml
##' https://www.cpc.ncep.noaa.gov/products/precip/CWlink/daily_ao_index/history/method.shtml
##' https://en.wikipedia.org/wiki/Arctic_oscillation
##'
##' For reference see
##' Thompson, D.W.J., and J.M. Wallace, 2001: Regional Climate Impacts of the
##' Northern Hemisphere Annular Mode. Science, 293, 85-89.
##' and other references on the above websites.
##'
##' Associated code adapted from code generously shared by Chris Rooper.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month (1 to 12) of value}
##'   \item{anomaly:}{The AO index is defined using the daily or monthly 1000 hPa
##'   geopotential height anomalies from latitudes 20 deg N to 90 deg N. The anomalies
##'   are projected onto the AO loading pattern, which is
##'   defined as the first empirical orthogonal function of monthly mean
##'   1000 hPa geopotential height during the 1979-2000 period. The time series
##'   is then normalized with the monthly mean index's standard
##'   deviation. Such normalised monthly anomalies are given here.}
##' }
##' @examples
##' \dontrun{
##' ao
##' plot(ao)
##' plot(ao, smooth_over_year=TRUE)
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"ao"

##' ALPI - Aleutian Low Pressure Index
##'
##' The Aleutian Low Pressure Index (ALPI) has been used to describe
##' decadal-scale changes in North Pacific climate-ocean conditions and is linked
##' to patterns in marine productivity.
##'
##' The Aleutian Low atmospheric pressure system is a semi-permanent feature of
##' the North Pacific, generally centered over the Aleutian Islands. The Aleutian
##' Low strengthens in winter, and weakens the following spring; however the relative intensity of low pressures can vary
##' greatly from year to year. The Aleutian Low affects the intensity of winter
##' storms and the direction of atmospheric circulation off the west coast of
##' North America, since the size and position of the Aleutian Low determines
##' the relative waviness of the westerlies. It was mentioned several times at
##' the 2024 State of the Pacific Ocean meeting, prompting us to update it in
##' pacea (it was previously only available to 2015).
##'
##' A relatively weak and northward
##' positioned Aleutian Low results in a direct westerly flow in the atmosphere
##' over the North Pacific (i.e. westerly winds).
##'
##' The ALPI was developed at the Pacific Biological Station (Fisheries and
##' Oceans Canada) in 1993, and updated with documented code by Surry and King (2015). It requires the
##' computation of the mean area (in \eqn{10^6 \mbox{km}^2}) in the North Pacific that has a sea level pressure
##' lower than 100.5 kPa in winter months (December to March). The ALPI is computed as the
##' anomaly from a long-term mean area (1950-1997) from a gridded sea surface pressure data
##' obtained from the National Center of Atmospheric Research (Surry and King 2015).
##' Positive ALPI values indicate an intense Aleutian Low relative to the long-term mean.
##'
##' Chris Rooper used the documented R code provided by Surry and King
##' (2015) to calculate values from 2016 to 2022, and these are now included in
##' pacea. The code could will be incorporated into pacea at some point (see progress
##' at https://github.com/pbs-assess/pacea/issues/54), but Chris thinks the
##' websites that the data come from have changed, so this might still be a bit
##' of work. Some of the spatial R packages used have since been
##' replaced by newer ones, which may also take a bit of time.
##'
##' Much of the above is adapted from:
##'
##' Surry, A.M., and King, J.R (2015). A new method for calculating ALPI: The
##' Aleutian Low Pressure Index. Canadian Technical Report of Fisheries and Aquatic Sciences. 3135: v + 31 p.
##' https://waves-vagues.dfo-mpo.gc.ca/library-bibliotheque/359380.pdf
##'
##' and ALPI's use in
##'
##' Haigh, R., P.J. Starr, A.M. Edwards, J.R. King and J. Lecomte (2019). Stock
##' assessment for Pacific Ocean Perch (Sebastes alutus) in Queen Charlotte
##' Sound, British Columbia in 2017. DFO Canadian Science Advisory Secretariat
##' Research Document 2018/038. v + 227 p.
##' http://www.dfo-mpo.gc.ca/csas-sccs/Publications/ResDocs-DocRech/2018/2018_038-eng.pdf
##'
##' Also see references within Surry and King (2015), plus
##' https://open.canada.ca/data/en/dataset/4bb821ce-bef7-46d3-95d2-064065f1bda4
##' that houses the original values.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{anomaly:}{the area of the Aleutian Low is calculated as the mean area of the North Pacific with sea level
##' pressure less than or equal to 100.5 kPa, where the mean is over the four
##' monthly values from December to March (the value for 2015 corresponds to
##' December 2014 to March 2015). The `anomaly` given here is the resulting ALPI
##' calculated as the anomaly of the area of the Aleutian Low from the long-term
##' (1950-1997) mean of \eqn{5.524183 \times 10^6 \mbox{km}^2}. Values are
##'   those in Table 4 of King and Surry (2015), and units of ALPI
##' are \eqn{10^6 \mbox{km}^2}.}
##' }
##'
##' @examples
##' \dontrun{
##' alpi
##' plot(alpi)
##' }
##' @author Andrew Edwards
##' @source Generated from running
##'   `data-raw/coastwide-indices/coastwide-indices.R` and then (once) `data-raw/coastwide-indices/alpi-update.R`
"alpi"

##' Summary of climatic and oceanographic indices in pacea
##'
##' @format A tibble with columns:
##' \describe{
##'   \item{Object:}{name in pacea (use ?<object> for help file}
##'   \item{Description:}{Long name}
##'   \item{Resolution:}{Monthly or annual resolution}
##'   \item{Start year:}{Start year of time series}
##'   \item{End year:}{End year of time series}
##' }
##'
##' @examples
##' \dontrun{
##' pacea_indices
##' knitr::kable(pacea_indices)   # in vignette and README
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"pacea_indices"


##' Pacific Hake annual age-0 recruitments as estimated by the most recent
##' (2025) stock assessment.
##'
##' The Pacific Hake stock is managed and assessed through an Agreement between
##' Canada and the United States. The recruitment estimates come from the most
##' recent joint stock assessment, and, importantly, are for the coastwide stock
##' from California to British Columbia.
##'
##' Pacific Hake are a migratory species, generally spawning off southern
##' California in the winter spawning season and migrating to coastal areas
##' between northern California and northern British Columbia during the rest of
##' the year. The stock tends to move farther to the north in the summer during
##' warmer years compared to cool years.
##'
##' The stock is important to ecosystem dynamics in the Eastern
##' Pacific Ocean due to its relatively large total biomass and potentially large
##' role as both prey and predator. It has highly variable recruitment, as seen
##' by typing `plot(hake_recruitment)`.
##'
##' The stock is assessed as a single migratory stock, so it is important to
##' realise (in the context of analyses for Canadian waters) that these estimates are for the
##' full coastwide stock. Results from the biannual coastwide acoustic survey show how the
##' biomass of age-2 and older fish in Canadian waters can vary between years
##' (Figure 2 of most recent assessment).
##'
##' The `hake_recruitment` (and `hake_biomass`) estimates are from a Bayesian statistical catch-at-age
##' model, that is fit to the acoustic survey index of biomass, an index of
##' age-1 fish from the survey, annual commercial catch-at-age data, and
##' age-composition data from the survey and commercial fisheries.
##'
##' Note that recruitments for current and recent years have little data to
##' estimate them, and so can essentially come from the assumed distribution of
##' recruitments. They should therefore likely be excluded from any analyses, as
##' they are not based on data. Exactly how many years are affected can depend
##' upon the timing of the assessment relative to the most recent biannual
##' survey.
##'
##' Historical estimates of recruitment and biomass will change from stock assessment to stock
##' assessment, and so we use `hake_recruitment` to represent
##' the results from the most recent assessment (currently 2025), and also save
##' `hake_recruitment_2025`, `hake_recruitment_2024`,
##' and `hake_recruitment_2023` for the results from
##' the 2025, 2024, and 2023 assessments (the 2023 results were the first ones included
##' in `pacea`). This is so that you can always refer to a specific set of
##' assessment results (rather than have your analyses change because you have
##' updated `pacea` and we have replaced `hake_recruitment` with results from a
##' new assessment). The same holds for the other hake objects, namely
##' `hake_biomass`, `hake_recruitment_over_2010`, and
##' `hake_recruitment_over_R0`; i.e. each is also saved with the assessment year
##' appended.
##'
##' The 2023 assessment is:
##'
##' Berger, A.M., C.J. Grandin, K.F. Johnson and A.M. Edwards. 2023. Status of
##' the Pacific Hake (whiting) stock in U.S. and Canadian waters in
##' 2023. Prepared by the Joint Technical Committee of the U.S. and Canada
##' Pacific Hake/Whiting Agreement, National Marine Fisheries Service and
##' Fisheries and Oceans Canada. 208 p.
##' https://media.fisheries.noaa.gov/2023-02/2023-hake-assessment-post-srg_web.pdf
##'
##' The 2024 assessment is:
##'
##' Grandin, C.J., K.F. Johnson, A.M. Edwards and A.M. Berger. 2024. Status of
##' the Pacific Hake (whiting) stock in U.S. and Canadian waters in
##' 2024. Prepared by the Joint Technical Committee of the U.S. and Canada
##' Pacific Hake/Whiting Agreement, National Marine Fisheries Service and
##' Fisheries and Oceans Canada. 246 p.
##' https://media.fisheries.noaa.gov/2024-02/hake-assessment-2024.pdf
##'
##' The 2025 assessment is:
##'
##' Johnson, K.F., A.M. Edwards, A.M. Berger, C.J. Grandin, and C.R. Wetzel.
##' 2025. Status of the Pacific Hake (whiting) stock in U.S. and Canadian
##' waters in 2025. Prepared by the Joint Technical Committee of the U.S. and
##' Canada Pacific Hake/Whiting Agreement, National Marine Fisheries Service and
##' Fisheries and Oceans Canada. 286
##' p.https://s3.amazonaws.com/media.fisheries.noaa.gov/2025-02/Status-Pacific-Hake-whiting-US-and-Canadian-waters-2025.pdf

##' @format A tibble also of class `pacea_recruitment` with columns:
##' \describe{
##'   \item{year:}{year of the recruitment estimate}
##'   \item{low:}{low end (2.5th percentile) of the 95\% credible interval for
##'   recruitment, billions of age-0 fish}
##'   \item{median:}{median estimate of recruitment, billions of age-0 fish}
##'   \item{high:}{high end (97.5th percentile) of the 95\% credible interval for
##'   recruitment, billions of age-0 fish}
##'  }
##'
##' @examples
##' \dontrun{
##' hake_recruitment
##' plot(hake_recruitment)
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running (in the hake repository)
##'   `pacea_save()` and then here `data-raw/groundfish/hake.R`.
"hake_recruitment"

##' @rdname hake_recruitment
"hake_recruitment_2023"

##' @rdname hake_recruitment
"hake_recruitment_2024"

##' @rdname hake_recruitment
"hake_recruitment_2025"

##' Pacific Hake annual spawning stock biomass (females only) as estimated by
##' the most recent (2025) stock assessment.
##'
##' The Pacific Hake stock is managed and assessed through an Agreement between
##' Canada and the United States. The spawning stock biomass (mature females) estimates come from the most
##' recent joint stock assessment, and, importantly, are for the coastwide stock
##' from California to British Columbia.
##'
##' See `?hake_recruitment` for further details and references, and explanations
##' of `hake_biomass_2025`, `hake_biomass_2024`, and `hake_biomass_2023`.
##'
##' @format A tibble also of class `pacea_biomass` with columns:
##' \describe{
##'   \item{year:}{year of the estimate of spawning stock biomass (mature
##'   females), where the estimate is for the start of the year}
##'   \item{low:}{low end (2.5th percentile) of the 95\% credible interval for
##'   biomass, units as for `median`}
##'   \item{median:}{median estimate of biomass, in millions of tonnes of female
##'   spawning biomass at the start of the year}
##'   \item{high:}{high end (97.5th percentile) of the 95\% credible interval for
##'   biomass, units as for `median`}
##'  }
##'
##' @examples
##' \dontrun{
##' hake_biomass
##' plot(hake_biomass)
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running (in the hake repository)
##'   `pacea_save()` and then here `data-raw/groundfish/hake.R`.
"hake_biomass"

##' @rdname hake_biomass
"hake_biomass_2023"

##' @rdname hake_biomass
"hake_biomass_2024"

##' @rdname hake_biomass
"hake_biomass_2025"

##' Pacific Hake annual total biomass of age-1 fish as estimated by
##' the most recent (2025) stock assessment.
##'
##' The Pacific Hake stock is managed and assessed through an Agreement between
##' Canada and the United States. These estimates comes from the most
##' recent joint stock assessment, and, importantly, are for the coastwide stock
##' from California to British Columbia.
##'
##' See `?hake_recruitment` for further details and references, and explanations
##' of `hake_total_biomass_age_1_2025` and `hake_total_biomass_age_1_2024`. Credible intervals were not easily
##' available but may be included in future updates.
##'
##' @format A tibble also of class `pacea_biomass` with columns:
##' \describe{
##'   \item{year:}{year of the estimate of total age-1 biomass (all females and
##'   males), where the estimate is for the start of the year}
##'   \item{median:}{median estimate of age-1 biomass, in thousands of tonnes at
##'   the start of the year}
##'  }
##'
##' @examples
##' \dontrun{
##' hake_total_biomass_age_1
##' plot(hake_total_biomass_age_1)
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running (in the hake repository)
##'   `pacea_save()` and then here `data-raw/groundfish/hake.R`.
"hake_total_biomass_age_1"

##' @rdname hake_total_biomass_age_1
"hake_total_biomass_age_1_2024"

##' @rdname hake_total_biomass_age_1
"hake_total_biomass_age_1_2025"

##' Pacific Hake annual age-0 recruitments divided by recruitments in 2010, as
##' estimated by the most recent stock assessment.
##'
##' This is calculated to improve understanding when comparing recruitments
##' between years. A survey of participants in the stock assessment process
##' found that all but one respondent correctly inferred from the standard plot
##' `plot(hake_recruitment)` that the 2014 recruitment has zero probability of
##' being as large as the (well-known large) 2010 recruitment.
##'
##' For each Markov chain Monte Carlo (MCMC) sample the recruitment in a year is
##' divided by the recruitment in 2010, and then median and credible intervals
##' are calculated for each year across all samples.
##'
##' For more details see Appendix H of the 2022 assessment at
##' https://media.fisheries.noaa.gov/2022-02/2022-hake-assessment-post-srg.pdf.
##' Figure 31 of the 2023 assessment shows the 2023 results.
##'
##' See `?hake_recruitment` for further details and reference regarding hake,
##' and explanations of `hake_recruitment_over_2010_2023` etc.
##'
##' @format A tibble also of class `pacea_recruitment` with columns:
##' \describe{
##'   \item{year:}{year of the estimate of scaled recruitment}
##'   \item{low:}{low end (2.5th percentile) of the 95\% credible interval for
##'   the scaled recruitment, unitless}
##'   \item{median:}{median estimate of scaled recruitment, unitless}
##'   \item{high:}{high end (97.5th percentile) of the 95\% credible interval for
##'   the scaled recruitment, unitless}
##'  }
##'
##' @examples
##' \dontrun{
##' hake_recruitment_over_2010
##' plot(hake_recruitment_over_2010)  # the code automatically plots in red and
##'   adds the line at 1
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running (in the hake repository)
##'   `pacea_save()` and then here `data-raw/groundfish/hake.R`.
"hake_recruitment_over_2010"

##' @rdname hake_recruitment_over_2010
"hake_recruitment_over_2010_2023"

##' @rdname hake_recruitment_over_2010
"hake_recruitment_over_2010_2024"

##' @rdname hake_recruitment_over_2010
"hake_recruitment_over_2010_2025"

##' Pacific Hake annual age-0 recruitments divided by unfished
##' equilibrium recruitment, as estimated by the most recent stock assessment.
##'
##' This is calculated to improve understanding when comparing recruitments
##' between years, and somewhat scales out the uncertainty in the unfished
##' equilibrium recruitment ($R_0$).
##'
##' See `?hake_recruitment_over_2010` and `?hake_recruitment` for further
##' details and reference regarding hake, and explanations of
##' `hake_recruitment_over_R0_2023` etc.
##'
##'
##' @format A tibble also of class `pacea_recruitment` with columns:
##' \describe{
##'   \item{year:}{year of the estimate of scaled recruitment}
##'   \item{low:}{low end (2.5th percentile) of the 95\% credible interval for
##'   the scaled recruitment, unitless}
##'   \item{median:}{median estimate of scaled recruitment, unitless}
##'   \item{high:}{high end (97.5th percentile) of the 95\% credible interval for
##'   the scaled recruitment, unitless}
##'  }
##'
##' @examples
##' \dontrun{
##' hake_recruitment_over_R0
##' plot(hake_recruitment_over_R0)  # the code automatically plots in red and
##'   adds the line at 1
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running (in the hake repository)
##'   `pacea_save()` and then here `data-raw/groundfish/hake.R`.
"hake_recruitment_over_R0"

##' @rdname hake_recruitment_over_R0
"hake_recruitment_over_R0_2023"

##' @rdname hake_recruitment_over_R0
"hake_recruitment_over_R0_2024"

##' @rdname hake_recruitment_over_R0
"hake_recruitment_over_R0_2025"

##' Pacific Hake annual log-scale age-0 recruitment deviations from the
##' stock-recruitment curve, as estimated by the most recent stock assessment.
##'
##' For each Markov chain Monte Carlo (MCMC) sample there is an estimated
##' recruitment (in each year), plus a stock-recruitment-relationship value
##' based on that MCMC sample's estimate of steepness, unfished recruitment,
##' and spawning biomass. The difference (estimated minus
##' stock-recruitment-relationship value) is the deviation, which is given on a natural log scale.
##' Values are given for 1966 (initial year of the model) onwards.
##'
##' See `?hake_recruitment` for further details and reference regarding hake,
##' and explanations of `hake_recruitment_deviations_2024` etc.
##'
##' @format A tibble also of class `pacea_recruitment` with columns:
##' \describe{
##'   \item{year:}{year of the estimate of the recruitment deviation}
##'   \item{low:}{low end (2.5th percentile) of the 95\% credible interval for
##'   the log-scale recruitment deviation, unitless}
##'   \item{median:}{median estimate of log-scale recruitment deviation, unitless}
##'   \item{high:}{high end (97.5th percentile) of the 95\% credible interval for
##'   the log-scale recruitment deviation, unitless}
##'  }
##'
##' @examples
##' \dontrun{
##' hake_recruitment_deviations
##' plot(hake_recruitment_deviations)
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running (in the hake repository)
##'   `pacea_save()` and then here `data-raw/groundfish/hake.R`.
"hake_recruitment_deviations"

##' @rdname hake_recruitment_deviations
"hake_recruitment_deviations_2024"

##' @rdname hake_recruitment_deviations
"hake_recruitment_deviations_2025"

#' BC coastline
#'
#' A simple features object of the BC coastline
#'
#' Extent of BC coast includes the BC coast and Pacific portion of Canada's Exclusive Economic Zone, and any neighbouring land (e.g. US States).
#'
#' Source of initial bc_coast geometry shapes were loaded from 'rnaturalearth::ne_countries' at a 1:10M scale.
#'
#' @format A simple features multipolygon dataframe.
#' @examples
#' \dontrun{
#' bc_coast
#' plot(bc_coast)
#' }
#'
#' @source Generated from running `data-raw/coastline/coastline-eez.R`.
"bc_coast"

#' BC Exclusive Economic Zone (EEZ)
#'
#' A simple features object of the BC EEZ
#'
#' Source of BC EEZ is from 'PBSdata'.
#'
#' @format A simple features polygon dataframe.
#' @examples
#' \dontrun{
#' bc_eez
#' plot(bc_eez)
#' }
#'
#' @source Generated from running `data-raw/coastline/coastline-eez.R`.
"bc_eez"

#' Polygons masking layers for BC waters
#'
#' Simple features objects of BCCM ROMS data, inshore, and offshore regions of
#' BC Exclusive Economic Zone (EEZ) waters, and HOTSSea domain.
#'
#' Bathymetric classifications were used to derive a line to separate continental shelf (inshore) and deep sea regions. Includes a 10km buffer around the EEZ and limited by BCCM  data coverage.
#'
#' Source of bathymetric classifications:
#' GIS hub Pacific Marine Habitat Classes - obtained from: https://www.gis-hub.ca/dataset/marine-habitat-classes
#'
#' @format A simple features polygon dataframe.
#' \describe{
#'   \item{bccm_eez_poly}{BC EEZ boundary witha 10km buffer and clipped with BCCM data output boundary}
#'   \item{inshore_poly}{inshore (continental shelf) region of bccm_eez_poly}
#'   \item{offshore_poly}{offshore (deep seafloor) region of bccm_eez_poly}
#'   \item{hotssea_poly}{HOTSSea domain}
#'   \item{bccm_hotssea_poly}{combined full BCCM and HOTSSea domains}
#' }
#' @examples
#' \dontrun{
#' bccm_eez_poly
#' inshore_poly
#' offshore_poly
#' hotssea_poly
#' bccm_hotssea_poly
#' plot(bccm_eez_poly)
#' plot(inshore_poly)
#' plot(offshore_poly)
#' plot(hotssea_poly)
#' plot(bccm_hotssea_poly)
#' }
#'
#' @source Generated from running `data-raw/grids/make-mask-layer.R`,
#'   `..../make-mask-layer-hotssea.R`, or `..../make-mask-layer-full.R`
"bccm_eez_poly"

#' @rdname bccm_eez_poly
"inshore_poly"

#' @rdname bccm_eez_poly
"offshore_poly"

#' @rdname bccm_eez_poly
"hotssea_poly"

#' @rdname bccm_eez_poly
"bccm_hotssea_poly"


##' Metadata regarding buoys for sea surface temperature.
##'
##' Details regarding the buoys that are used for the data in
##' `buoy_sst`. Adapted from Andrea Hilborn's code at
##' https://github.com/IOS-OSD-DPG/Pacific_SST_Monitoring/blob/main/scripts/POI_latlon.R
##'
##' @format A tibble with columns:
##' \describe{
##'   \item{wmo_id:}{World Meteorological Organisation weather station id}
##'   \item{name:}{name describing the location}
##'   \item{type:}{type of buoy}
##'   \item{latitude:}{latitude}
##'   \item{longitude:}{longitude}
##'   \item{water_depth_m:}{depth of water (m) in which the buoy resides}
##'   \item{col_key:}{a colour key for plotting each buoy location or data}
##'   \item{stn_id:}{station id, as `C` followed by `wmo_id`, which is how
##'   Environment and Climate Change Canada refers to them, and to be consistent
##'   with Andrea's existing plots}
##'   \item{name_key:}{`station_id` followed by `name` for labelling plots if desired}
##'  }
##' @examples
##' \dontrun{
##' buoy_metadata       # and will get used in plotting code
##' }
##' @author Andrew Edwards and Andrea Hilborn
##' @source Generated from running `data-raw/buoys/buoy-metadata.R`.
"buoy_metadata"

##' Daily average sea surface temperatures for 19 buoys (yielding over 170,000
##' values) calculated with data from Environment and Climate Change Canada
##' (ECCC) and DFO.
##'
##' A tibble of daily average calculations of sea surface temperature in coastal
##' Canadian Pacific waters. The earliest data are from September 1987, and 18 buoys
##' were still providing data as of August 2026. See the example code below to see the
##' start and end dates for each buoy. See the two vignettes for example code
##' for visualising and analysing the data, including constructing climatologies
##' and anomalies for specific buoys and months of the year.
##'
##' All buoys are ECCC buoys, with DFO providing the historical and updated data
##' for 17 of them, and ECCC providing data for the other two that started
##' in October 2019 and are related to the Oceans Protection Plan.
##' Data are downloaded from https://data.cioospacific.ca/erddap/ when we
##' (developers) update `pacea` using `data-raw/buoys/buoy-sst.R`. That code
##' does a lot of wrangling of the data (so you don't have to!), such as using
##' some of the flags from Kellog et al. (2021), dealing with timezones,
##' ignoring pesky daylight savings time changes, and averaging over a day
##' (which we will refine, see Issue #26).
##'
##' All data is stored in `pacea`, and will be updated monthly. Data for the
##' two buoys from ECCC seems to be available with a lag of only an hour, whereas it's a
##' few days for the DFO data. If you need data as up-to-date as possible then
##' contact Andrew Edwards and he can update the package. Or do the following if
##' you understand it: clone the `pacea` repo from GitHub, `load_all()`, run
##' `data-raw/buoys/buoy-sst.R`, and you'll have your own up-to-date version of
##' pacea. Some of the DFO-based data are in the ECCC-based data, and so there is overlap.
##' We stuck with the download of the DFO data for pacea, though if you really want ECCC data to be used (as
##' it's slightly more up-to-date) we can look at checking the values are the
##' same and switching the workflow to used ECCC.
##'
##' See `buoy_metadata` for details on each buoy.
##'
##' Adapted from Andrea Hilborn's code at
##' https://github.com/IOS-OSD-DPG/Pacific_SST_Monitoring/blob/main/scripts/POI_latlon.R
##'
##' Kellogg, J.P., Rosenstock, N.L, Page, S.J., Hourston, R.A.S., Devred, E., and
##' Hannah, C.G. (2021). Quality Control of Weather/Wave Buoy Temperature Data Provided
##' by Environment and Climate Change
##' Canada. https://drive.google.com/file/d/1J6I8PFuDN0Ca-8wdjfmAWRmeylPGn_s4/view
##'
##' @format A tibble with columns:
##' \describe{
##'   \item{date:}{date (of class `Date`) used to calculate the `sst`, based on
##'   UTC -8 hours (i.e. Pacific Standard Time, not changing due to daylight savings)}
##'   \item{stn_id:}{station identifier, which is the World Meteorolgical
##'   Organisation id number
##'   (https://www.ndbc.noaa.gov/faq/staid.shtml#:~:text=The%20World%20Meteorological%20Organization%20(WMO,identifier%20assigned%20by%20deployment%20location)
##'   preceded by a `C`, which is how ECCC refers to them}
##'   \item{sst:}{calculated mean sea surface for that day at that station
##'   (based on Pacific Standard Time)}
##'  }
##' @examples
##' \dontrun{
##' buoy_sst
##'
##' # Calculate the range of dates for each buoy
##' library(dplyr)
##' buoy_ranges <- buoy_sst %>% group_by(stn_id) %>%
##'   summarise(start = min(date),
##'             end = max(date))
##' buoy_ranges
##' sort(buoy_ranges$start) # This start dates won't change as data are updated
##' # "1987-09-20" "1987-09-22" "1988-08-04" "1988-11-22" "1988-11-22"
##' # "1988-11-22" "1989-09-07" "1989-10-18" "1990-07-12" "1991-04-17"
##' # "1991-05-15" "1991-09-12" "1992-03-13" "1992-10-20" "1993-06-17"
##' # "1994-05-05" "2001-02-19" "2019-10-01" "2019-10-01"
##' sort(buoy_ranges$end)   # This end dates change as data are updated, except for
##'   ones that have ceased recording; these values are as of 2023-06-14 (the
##'   last two are the two for which data come from ECCC):
##' # "2016-12-09" "2020-07-04" "2022-04-17" "2022-05-15" "2022-09-08"
##' # "2023-05-14" "2023-06-11" "2023-06-11" "2023-06-11" "2023-06-11"
##' # "2023-06-11" "2023-06-11" "2023-06-11" "2023-06-11" "2023-06-11"
##' # "2023-06-11" "2023-06-11" "2023-06-14" "2023-06-14"
##'
##' ##' TODO Add plotting function example once written the code.
##' }
##' @author Andrew Edwards and Andrea Hilborn
##' @source Generated from running `data-raw/buoys/buoy-sst.R`.
"buoy_sst"

#' BCCM data layers
#'
#' List of available BCCM data layers for download. `_full` means layers over
#' the full original domain (extending down into US waters) and on a 2 km x 2 km
#' grid everywhere. Without `_full` means the layers restricted to Canada's
#' Exclusive Economic Zone, on a 2 km x 2 km grid inshore, and 6 km x 6km
#' offshore. See the two vignettes (rendered on the GitHub site) for details.
#'
#' @format table
#' @examples
#' \dontrun{
#' bccm_data
#' }
#'
#' @source Pena et al., 2019.
#' Generated from running `data-raw/data-key/data-list.R`
"bccm_data"

#' @rdname bccm_data
"bccm_data_full"

#' Optimal interpolation SST
#'
#' @description
#' Simple features objects of NOAA's Optimal Interpolation SST
#' \describe{
#'   \item{oisst_7day}{7-day mean sea surface temperature (deg C)}
#'   \item{oisst_month}{Monthly mean sea surface temperature in (deg C)}
#' }
#'
#' @details
#' From NOAA:
#' "The NOAA 1/4° Daily Optimum Interpolation Sea Surface Temperature (OISST) is a long term Climate Data Record that incorporates observations from different platforms (satellites, ships, buoys and Argo floats) into a regular global grid. The dataset is interpolated to fill gaps on the grid and create a spatially complete map of sea surface temperature. Satellite and ship observations are referenced to buoys to compensate for platform differences and sensor biases."
#'
#' The data starts from 1981-09-01 and ends in the previous month from the current month. These data will be updated monthly.
#'
#' @format
#' \describe{
#'   \item{year}{Year}
#'   \item{week}{Calendar week}
#'   \item{month}{Calendar month}
#'   \item{sst}{Mean sea surface temperature, SST (deg C)}
#'   \item{sst_sd}{Standard deviation of SST}
#'   \item{sst_n}{Sample size of SST}
#'   \item{start_date}{Start date of mean SST estimate}
#'   \item{end_date}{End date of mean SST estimate}
#' }
#' `oisst_7day` An object of class sf with 2051650 rows and 8 columns.
#'
#' @usage oisst_7day
#' @examples
#' \dontrun{
#' head(oisst_7day)
#' }
#'
#' @source https://www.ncei.noaa.gov/products/optimum-interpolation-sst
#'
#' Generated from running `data-raw/erddap/OISST.R`.
"oisst_7day"

#' @rdname oisst_7day
#' @format
#' `oisst_month` An object of class sf with 464350 rows and 8 columns.
#' @usage oisst_month
"oisst_month"

##' Estimated abundance of Pacific Harbour Seals in each of seven regions
##'
##' The Pacific Harbour Seal (\emph{Phoca vitulina richardsi}) is the most abundant pinniped species in the
##' Northeast Pacific and is found throughout coastal and estuarine waters of
##' British Columbia. A coastwide survey of harbour seals was conducted from
##' 2015 to 2019 and used to inform the estimated trends in abundance given here.
##'
##' The Pacific Harbour Seal stock in Canada is
##' assessed as a single stock. The coastwide abundance of harbour
##' seals in British Columbia was assessed through aerial surveys conducted over multiple
##' years, and corrected for area covered, survey timing relative to peak
##' pupping, and proportion of seals hauled out during surveys. Estimated
##' abundance was calculated for seven regions: the Strait of Georgia (SOG),
##' West Coast Vancouver Island (WCVI), Queen Charlotte Strait (QCS), Discovery
##' Passage (DP), Central Mainland Coast (CMC), Northern Mainland Coast (NMC),
##' and Haida Gwaii (HG); see Figure 1 of DFO (2022) for a map showing the
##' regions. The coastwide estimates are also given (labelled `Coastwide` so the
##' plot title is capitalised), for which the means are calculated as the sum of
##' the regions' means and the `low` and `high` values as TODO ???
##'
##'
##' The estimated abundances
##' were calculated using Generalised Additive Models (GAMs), and are included here
##' (reproducing the trends shown in Figure 3 of DFO, 2022). See that figure to see
##' the amount of data available in each region; these data can be added to
##' `pacea` if desired -- please let us know. The final year of data in each
##' region is saved in the object `harbour_seals_data_final_year`.
##'
##' For further details see DFO (2022), from which some of the above text was
##' adapted. Full details of the underlying modelling should be available in the
##' resulting Research Document (check
##' https://www.isdm-gdsi.gc.ca/csas-sccs/applications/events-evenements/result-eng.asp?DateMatch=on&StartDate=&ToDate=&mode=0&desc=PHOCA+VITULINA+RICHARDSI&mode1=0&location=&B1=Search for updates).
##'
##' DFO. 2022. Stock Assessment of Pacific Harbour Seals (\emph{Phoca vitulina richardsi}) in Canada in
##' 2019. DFO Canadian Science Advisory Secretariat Science Advisory
##' Report. 2022/034.
##' https://www.dfo-mpo.gc.ca/csas-sccs/Publications/SAR-AS/2022/2022_034-eng.html
##'
##' See also: `harbour_seals_data_final_year` for the year of the final data for
##'   each region.
##' @format A tibble also of class `pacea_harbour_seals` with columns:
##' \describe{
##'   \item{date:}{Date of the GAM estimate of abundance; there is a time step
##'   of about 250 days in the GAM, hence some years have more than one value
##'   and so we give a date rather than a year}
##'   \item{region:}{the region that the estimate corresponds to; one of SOG,
##'   WCVI, QCS, DP, CMC, NMC, HG, or Coastwide}
##'   \item{low:}{low end of the estimate of abundance, defined as
##'   the upper value of the 95% confidence interval (calculated on the log
##'   scale) from the GAM}
##'   \item{mean:}{mean estimate of abundance, numbers of seals (in that region)}
##'   \item{high:}{high end of the estimate of abundance, defined as
##'    the lower value of the 95% confidence interval (calculated on the log
##'   scale) from the GAM}
##'  }
##'
##' @examples
##' \dontrun{
##' harbour_seals
##' plot(harbour_seals)
##' plot(harbour_seals, region = "SOG")
##' plot(harbour_seals, include_coastwide = FALSE)
##' }
##' @author Andrew Edwards
##' @source Estimates provided by Strahan Tucker, then wrangled and imported using
##'   `data-raw/mammals/harbour-seals/harbour-seals.R`.
"harbour_seals"

##' Final year of Pacific Harbour Seals survey in each of seven regions
##'
##' Used for understanding the final year of data for the estimates contained in `harbour_seals`
##' (since some are projections beyond the data). Also see `?harbour_seals`.
##'
##' @format A tibble with columns:
##' \describe{
##'   \item{region:}{the region that the final year corresponds to; one of SOG,
##'   WCVI, QCS, DP, CMC, NMC, or HG}
##'   \item{final_year:}{final year of the data for that region}
##'  }
##' @examples
##' \dontrun{
##' harbour_seals_data_final_year
##' }
"harbour_seals_data_final_year"

#' 200m isobath for separating inshore and offshore Pacific using bathymetry
#'
#' These coordinates roughly follow the continental shelf (200m depth) to provide the inshore and offshore boundary. The line is coarse and therefore ignores canyons.
#'
#' @format sf multilinestring object
#'
#' @examples
#' \dontrun{
#' isobath_200m
#' plot(isobath_200m)
#' plot(bccm_eez_poly, add = TRUE)
#' }
#'
#' @source Generated from running `data-raw/roms/isobath_sfline.R`.
"isobath_200m"


##' Zooplankton anomalies in the Strait of Georgia
##'
##' Biomass anomalies of zooplankton biomass from 1996 onwards for the deep
##' waters, defined as
##' bottom depths greater than 50 m, of the central and northern Strait of
##' Georgia (see map in Perry et al., 2021). These extend the
##' time series calculated by Perry
##' et al. (2021) which was up to 2018, and as updated annually by Kelly Young in DFO's
##' State of the Pacific Ocean Report (see Young et al., 2023 and later versions);
##' values here extend into more recent years.
##'
##' Following description is adapted from Young et al. (2023).
##'
##' Zooplankton samples have been collected at approximately 20 standardized
##' stations monthly from February to October since 2015, with historic (but
##' sporadic sampling effort) data going back to 1995. Biomass was calculated
##' from the deep trawls, with bottom depths greater than 50 m and vertical net
##' haul samples that covered over 70\% of the water column. Data were restricted
##' to the central and northern Strait of Georgia (averaged together)
##' as they have the most complete time series available.
##'
##' For historical comparison, the seasonal variability in
##' the zooplankton data was removed by calculating a regional, log10-scale
##' biomass anomaly for selected species groups for a given year. A multi-year
##' (1996 to most recent year) average seasonal cycle (climatology) was
##' calculated as a baseline to compare monthly conditions during any single
##' year. Seasonal anomalies were then averaged within each year to give an annual
##' anomaly (for details see Perry et al., 2021).
##'
##' See examples and zooplankton vignette.
##'
##' This dataset is updated annually in time for the State of the Pacific Ocean
##' meeting each March. The recent years of the dataset can get updated as
##' further samples are analysed. So we additionally save the dataset each year
##' with the year of the analysis appended to `zooplankton_sog`. So
##' `zooplankton_sog_2024` was conducted for the 2024 State of the Pacific Ocean
##' report (and has data ending in 2023), and `zooplankton_sog_2026` was
##' conducted for the 2026 report. The most recent available dataset is also
##' saved as `zooplankton_sog`.
##'
##' This is so that you can always refer to a specific set of
##' anomalies (rather than have your analyses change because you have
##' updated `pacea` and we have replaced `zooplankton_sog` with updated
##' results). This approach is also done for hake-related pacea objects.
##'
##' Perry, R.I., Young, K., Galbraith, M., Chandler, P., Velez-Espino A.,
##' Baillie S. (2021). Zooplankton variability in the Strait of Georgia, Canada,
##' and relationships with the marine survivals of Chinook and Coho salmon. PLoS
##' ONE 16(1):e0245941. https://doi.org/10.1371/journal.pone.0245941
##'
##' Young, K., Galbraith, M., Sastri, A., and Perry, R.I. (2023). Zooplankton
##' status and trends in the central and northern Strait of Georgia, 2022. Pages
##' 215-218 of Boldt, J.L., Joyce, E., Tucker, S., and Gauthier,
##' S. (Eds.). 2023. State of the physical, biological and selected fishery
##' resources of Pacific Canadian marine ecosystems in 2022. Canadian Technical
##' Report of Fisheries and Aquatic Sciences. 3542: viii+312 p.
##' https://www.dfo-mpo.gc.ca/oceans/publications/soto-rceo/2022/pac-technical-report-rapport-technique-eng.html
##'
##' @format A tibble also of class `pacea_zooplankton` with the following
##'   columns, where `total_biomass` onwards represents the annual anomaly of
##'   the specified species group in \eqn{\log10 \mbox{g m}^{-2}}:
##' \describe{
##'   \item{year:}{year of the calculated anomalies}
##'   \item{number_samples:}{total number of samples used for the annual
##' anomalies; this matches the `Total` column in Table 3 of Perry et al. (2021),
##' though only up to 2013; from 2014-2018 the numbers here are higher due to further
##' samples being processed. Data from 2019 onwards were not available for the
##' Perry at al. (2021) study.}
##'   \item{volume_filtered:}{total volume of water filtered for all tows,
##'   \eqn{\mbox{m}^3}.}
##'   \item{total_biomass:}{Total biomass}
##'   \item{amphipods_gammarid:}{Gammarid amphipods}
##'   \item{amphipods_hyperiid:}{Hyperiid amphipods}
##'   \item{benthic_larvae:}{Benthic larvae}
##'   \item{calanoid_copepods_large:}{Calanoid copepods (large)}
##'   \item{calanoid_copepods_medium:}{Calanoid copepods (medium)}
##'   \item{calanoid_copepods_small:}{Calanoid copepods (small)}
##'   \item{cephalopoda:}{Cephalopoda}
##'   \item{chaetognatha:}{Chaetognatha}
##'   \item{cladocera:}{Cladocera}
##'   \item{ctenophora:}{Ctenophora}
##'   \item{euphausiids:}{Euphausiids}
##'   \item{fish:}{Larval fish}
##'   \item{larvacea:}{Larvacea}
##'   \item{medusae:}{Medusae}
##'   \item{mysids:}{Mysids}
##'   \item{natantia:}{Natantia}
##'   \item{non_calanoid_copeopods:}{Non-calanoid copeopods}
##'   \item{ostracoda:}{Ostracoda}
##'   \item{other:}{Other taxa}
##'   \item{pelagic_polychaeta:}{Pelagic polychaeta}
##'   \item{pteropods:}{Pteropods}
##'   \item{repantia:}{Repantia}
##'   \item{scyphozoa:}{Scyphozoa}
##'   \item{siphonophorae:}{Siphonophorae}
##'  }
##'
##' @examples
##' \dontrun{
##' # Also see zooplankton vignette
##' zooplankton_sog
##' plot(zooplankton_sog)    # Default is total_biomass, calls plot.pacea_zooplankton()
##' plot(zooplankton_sog, species_group = "cladocera")  # y-axis name is automated
##' plot(zooplankton_sog_2024)   # Default plot for the original values in
##' pacea, that have since been updated
##' }
##' @author Andrew Edwards
##' @source Anomalies calculated and provided by Kelly Young, then wrangled and imported using
##'   `data-raw/zooplankton/zooplankton.R`
"zooplankton_sog"

##' @rdname zooplankton_sog
"zooplankton_sog_2024"

##' @rdname zooplankton_sog
"zooplankton_sog_2026"

##' Zooplankton anomalies in the Strait of Georgia -- long names for y-axis labels
##'
##' For automated plotting of columns of `zooplankton_sog`,
##' `zooplankton_sog_axis_names` contains expressions that correctly format to
##' give the y-axis label. Gets automatically used by
##' `plot.zooplankton_index()`, which gets automatically called by
##' `plot(zooplankton_sog)`. Should not really be needed by user. To see the
##' expressions used for the axis names, type
##' `zooplankton_sog_axis_names$axis_name`. Then to adapt one, find the
##' appropriate one and adapt that as necessary for `ylab`, see examples and
##' zooplankton vignette.
##'
##' @format A tibble with columns:
##' \describe{
##'   \item{species_group_name:}{the available values for `species_group_name`,
##'   as given by the columns of `zooplankton_sog` from `total_biomass` onwards}
##'   \item{axis_name :}{an expression to give a correct y label for the default
##' plots
##'   (not just the `species_group_name` shorthand),
##'   including getting the units (with superscripts) correct}
##'   \item{in_perry_fig_s1:}{logical whether or not the species group is in the
##'   20 figures shown in Figures S1 of Perry et al. (2021); see the zooplankton
##' vignette.}
##'   \item{heatmap_axis_name :}{an expression to give a correct y label for the
##' ecosystem summary heatmap-style plot of indices (so do not need units)}
##'  }
##'
##' @examples
##' \dontrun{
##' # Not really needed by user, gets used to automate the y-axis name, eg:
##' plot(zooplankton_sog, species_group = "cladocera")
##' # To see them all:
##' zooplankton_sog_axis_names$axis_name
##' # Then adapt the relevant one and, enclosing it in `expression()`, use as an
##' #  argument for `ylab` when making your plot. For example, cladocera one is:
##' # paste(plain(Cladocera) * " " * plain(anomaly) * ", " * log[10] *
##'      " " * g * " " * m^-2)
##' # Can manually adapt that to do:
##' plot(zooplankton_sog, species_group = "cladocera",
##'   ylab = expression(plain(Anomaly) * " " * plain(of) * " " * plain(Cladocera) * ", " * log[10] *
##'      " " * g * " " * m^-2))
##' }
##' @author Andrew Edwards
##' @source Created, based on Kelly Young's descriptions, in
##'   `data-raw/zooplankton/zooplankton.R`
"zooplankton_sog_axis_names"


#' Geospatial pacea grid - BC coastline grid template
#'
#' A simple features object of the grid used for interpolation of British Columbia continental margin (BCCM) model. The grid is divided into two regions with differing resolutions: a higher resolution inshore 2km x 2km grid and lower resolution offshore 6km x 6km grid. The boundary between the two regions is created using the 200m isobath along the continental shelf.
#'
#' Grid cells were removed where the overlapped land using the 'bc_coast' shapefile in pacea. The grid only covers the Canadian Pacific EEZ region with a 10km buffer.
#'
#' @format A simple features dataframe.
#' @examples
#' \dontrun{
#' head(grid26)
#' plot(grid26)
#'
#' # convert to sf points object
#' library(sf)
#' grid26_points <- st_centroid(grid26)
#' }
#'
#' @source Generated from running `data-raw/grids/create-grid.R`.
"grid26"

##' Pacific Herring annual age-2 recruitments as estimated by the most recent
##' stock assessment, for each of the five major stock assessment regions.
##'
##' Pacific Herring (\emph{Clupea pallasii}) abundance in British Columbia is assessed using a
##' Bayesian statistical catch-age model. There are five major herring stock assessment regions: Haida Gwaii (HG),
##' Prince Rupert District (PRD), Central Coast (CC), Strait of Georgia (SoG), and
##' West Coast of Vancouver Island (WCVI). (There are also two minor regions but
##' full stock assessments are not done for those). Results for the five major
##' regions are included in pacea. The most recent assessment is DFO (2024); see
##' that and references within for full details, including the map in Figure 1
##' that denotes the regions. Note that recruitments are calculated for age-2
##' fish, and that uncertainty is given by 90\% credible intervals, defined as
##' the 5th and 95th percentiles, (whereas the
##' hake recruitments in pacea correspond to age-0 fish and 95\% credible
##' intervals, defined as the 2.5 and 97.5 percentiles).
##'
##' Historical estimates of recruitment and biomass will change from stock assessment to stock
##' assessment, and so we use `herring_recruitment` to represent
##' the results from the most recent assessment (currently for the status in
##' 2023, with the reference being DFO 2024), and also save
##' these as `herring_recruitment_2023` so that they will be preserved in future
##' updates of `pacea`. This is so that you can always refer to a specific set of
##' assessment results (rather than have your analyses change because you have
##' updated `pacea` and we have replaced `herring_recruitment` with results from a
##' new assessment). The same holds for the other herring object, namely
##' `herring_spawning_biomass`; i.e. it is also saved with the assessment year
##' appended.
##'
##' The 2023 status and results included here are given in DFO (2024):
##'
##' DFO. 2024. Stock Status Update with Application of Management Procedures for
##' Pacific Herring (\emph{Clupea pallasii}) in British Columbia: Status in 2023
##' and Forecast for 2024. DFO Canadian Science
##' Advisory Secretariat Science Response 2024/001. 65 p.
##' https://publications.gc.ca/collections/collection_2024/mpo-dfo/fs70-7/Fs70-7-2024-001-eng.pdf
##'
##' @format A tibble also of class `pacea_herring_recruitment` with columns:
##' \describe{
##'   \item{year:}{year of the recruitment estimate for age-2 fish}
##'   \item{low:}{low end (5th percentile) of the 90\% credible interval for
##'   recruitment, billions of age-2 fish}
##'   \item{median:}{median estimate of recruitment, billions of age-2 fish}
##'   \item{high:}{high end (95th percentile) of the 90\% credible interval for
##'   recruitment, billions of age-2 fish}
##'  }
##'
##' @examples
##' \dontrun{
##' herring_recruitment
##' plot(herring_recruitment)
##' plot(herring_recruitment, region = "HG")
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running `data-raw/herring/herring.R`, which uses
##'   model results provided by Matthew Grinnell.
"herring_recruitment"

##' @rdname herring_recruitment
"herring_recruitment_2023"

##' Pacific Herring annual spawning stock biomass (males and females) as
##' estimated by the most recent stock assessment for each of the five major
##' stock assessment regions.
##'
##' Spawning biomass is calculated for each major stock assessment region
##' separately, and is calculated for males and females combined. Note that in
##' the assessment (DFO, 2024) spawning biomass is calculated for 2024, but that
##' is a projection assuming zero catch, and so is excluded here.
##'
##' See `?herring_recruitment` for further details and references, and explanations
##' of `herring_spawning_biomass_2023`.
##'
##' @format A tibble also of class `pacea_herring_biomass` with columns:
##' \describe{
##'   \item{year:}{year of the estimate of spawning stock biomass (males and
##'   females)}
##'   \item{low:}{low end (5th percentile) of the 90\% credible interval for
##'   biomass, units as for `median`}
##'   \item{median:}{median estimate of spawning biomass, in thousands of tonnes
##'   of spawning biomass}
##'   \item{high:}{high end (95th percentile) of the 90\% credible interval for
##'   biomass, units as for `median`}
##'  }
##'
##' @examples
##' \dontrun{
##' herring_spawning_biomass
##' plot(herring_spawning_biomass)
##' plot(herring_spawning_biomass, region = "HG")
##' }
##' @author Andrew Edwards
##' @source Generated from Andy running `data-raw/herring/herring.R`, which uses
##'   model results provided by Matthew Grinnell.
"herring_spawning_biomass"

##' @rdname herring_spawning_biomass
"herring_spawning_biomass_2023"

#' Geospatial pacea grid - BC coastline grid template with depth data
#'
#' TODO Needs updating, plus vignette, when we have time; see Issue 48. A simple
#' features object of the grid used for interpolation of British Columbia
#' continental margin (BCCM) model. The grid is divided into two regions with
#' differing resolutions: a higher resolution inshore 2km x 2km grid and lower
#' resolution offshore 6km x 6km grid. The boundary between the two regions is
#' created using the 200m isobath along the continental shelf.
#'
#' TODOGrid cells were removed where the overlapped land using the 'bc_coast' shapefile in pacea. The grid only covers the Canadian Pacific EEZ region with a 10km buffer.
#'
#' @format A simple features dataframe, with columns `x` (the geometry),
#'   `mean_depth`, `min_depth`, and `max_depth`. Depths are negative because
#'   there are a few positive ones (above sea level) along the coastlines, which
#'   we will look at in more detail. NB we will make the depths all positive at
#'   some point as that's more logical (well, except for donig physical
#'   oceanography models).
#' @examples
#' \dontrun{
#' head(grid26_depth)
#' plot(grid26_depth)  # not great as it shows the grid, this is better:
#' grid26_depth %>%
#'  ggplot(.) +
#'  geom_sf(aes(fill=mean_depth),
#'          colour=NA)
#'
#' # convert to sf points object - from gri26 help TODO
#' #library(sf)
#' #grid26_points <- st_centroid(grid26)
#' #}
#'
#' @source Generated from running `data-raw/depth/depth.R`.
"grid26_depth"

#' HOTSSea data layers
#'
#' List of available hotssea data layers for download.
#'
#' @format table
#' @examples
#' \dontrun{
#' hotssea_data
#' }
#'
#' @source Oldford et al., 2024.
#' Generated from running `data-raw/data-key/data-list.R`
"hotssea_data"

##' BI -- North Pacific Current Bifurcation Index
##'
##' The North Pacific Current Bifurcation Index is an annual index indicating
##' the north-south variation of where the North Pacific Current bifurcates into
##' the northward-flowing Alaska Current and the southward-flowing California Current.
##'
##' The North Pacific Current Bifurcation Index (BI) was developed by Malick et
##' al. (2017), who found that a northward-shifted bifurcation was associated
##' with increased salmon productivity in British Columbia and Washington State
##' waters. The BI is calculated by generating annual trajectories for 215
##' simulated drifters.
##' Simulated drifters were released annually on 1st February and locations were
##' tracked until 30th June, to reflect ocean conditions relevant to
##' seaward-migrating juvenile salmon.
##'
##' The BI for each year is calculated by first calculating the
##' proportion of the 215 simulated drifters that ended up south of their starting
##' latitude for that year. A high proportion of drifters ending south of
##' their starting location indicates a northward-shifted bifurcation (the
##' southward-flowing California Current is starting further north). A low
##' proportion of drifters ending south of their starting location indicates a
##' southward-shifted bifurcation (the southward-flowing California Current is
##' starting further south). The index is standardised by subtracting by the
##' time-series mean and dividing by the standard deviation. We provide absolute
##' numbers (the proportions, given by column `value`) in the pacea data object `bi` , as
##' well as the standardised index (column `anomaly`).
##'
##' Since the standardisation of the index will change as new years are added
##' (because the mean and standard deviation will get recalculated with the
##' longer time series), we also include a column `anomaly_2024` for the
##' anomalies calculated based on the proportions up to 2024, and will add
##' `anomaly_2025` etc. in future years. Therefore users can specify a
##' definitive anomaly index so that their analyses will not change when pacea
##' is updated in the future (or you can just refer to `anomaly` so that it does
##' change -- you just need to be aware of this). Users can also use
##' `standardise()` to standardise to any specified range.
##'
##' Values are updated annually by Michael Malick, and the values used here
##' are taken from his .csv file on GitHub:
##' https://github.com/michaelmalick/bifurcation-index/blob/main/share/bifurcation_index.csv.
##' Note that restricting the standardisation to only use the years up to and
##' including 2010 gives slight changes to the original index shown Malick et
##' al. (2017) because when first updating the index (in 2020) after
##' publication, a new landmask file was required (used to truncate drifter
##' tracks when they hit land) that had slightly different spatial resolution.
##'
##' Some of the above was adapted from Malick et al. (2017). See that for full
##' details, plus the code at
##' https://github.com/michaelmalick/bifurcation-index/. Thanks to Mike for
##' helpful discussions.
##'
##' Malick, M.J., et al. 2017. Effects of the North Pacific Current on the
##' productivity of 163 Pacific salmon stocks. Fisheries Oceanography
##' 26:268--281. https://doi.org/10.1111/fog.12190
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{value:}{absolute value of the proportion of the 215 simulated
##'   drifters that ended up south of their starting latitude in that year}
##'   \item{anomaly:}{standarised index of the `value` time series calculated by
##'   subtracting the mean and dividing by the standard deviation of the `value`
##'   time series. Note that numbers willchange in subsequent
##'   updates -- see Details}
##'   \item{anomaly_2024:}{standarised index of the `value` time series calculated by
##'   subtracting the mean and dividing by the standard deviation of the `value`
##'   time series, with the mean and standard deviation restricted to years up
##'   to and including 2024. The anomalies for years up to 2024 will not change
##'   in subsequent updates since the tandardisation is fixed; later years will
##'   be added (but will not affect the standardisation). See Details.}
##'  }
##' @examples
##' \dontrun{
##' bi
##' plot(bi)
##' }
##' @author Andrew Edwards
##' @source Generated from running `data-raw/coastwide-indices/coastwide-indices.R`.
"bi"

##' Fraser River discharge at Hope
##'
##' Fraser River discharge measured at Hope, British Columbia, since
##' 1912, of relevance for migrating salmon.
##'
##' Fraser River discharge is an important determinant of survival for Fraser
##' River Sockeye Salmon during juvenile migration from freshwater to the ocean,
##' and during return migration back to the spawning grounds.
##'
##' Data up to the end of 2023 were extracted from the Environment and Climate
##' Change Canada Historical Hydrometric Data website at https://wateroffice.ec.gc.ca/mainmenu/historical_data_index_e.html on 18 June 2025.
##'
##' Data from the start of 2024 onwards were extracted from the Environment and
##' Climate Change Canada Real-time Hydrometric Data website at https://wateroffice.ec.gc.ca/mainmenu/real_time_data_index_e.html on 9 July 2025 (or later when being updated).
##'
##' The Hope station is geographically located at  https://wateroffice.ec.gc.ca/map/index_e.html?type=historical&target_station=08MF005.
##'
##' The wateroffice.ec.gc.ca website provides the data as is, with a
##'  disclaimer at https://wateroffice.ec.gc.ca/disclaimer_info_e.html and a
##'  list of FAQs at https://wateroffice.ec.gc.ca/contactus/faq_e.html. It also
##'  provides details of changes in gauge type through time.
##'
##' From the websites we downloaded daily means, which are time-weighted averages
##'  of the 5-minute data between 0:00 and 24:00 (presumably older data has less
##'  resolution). For `fraser_discharge_mean` we calculate the mean of these daily
##'  values for each month. For `fraser_discharge_peak` we calculate the maximum
##'  of these daily values over each month. Units are \code{m^3 s^-1}. We will
##'  update these data sets on a monthly basis.
##'
##' From the website, the details are:
##' Type        Operation schedule       Gauge type
##' 1912-1949   Flow Continuous	         Manual
##' 1950-1995   Flow Continuous          Recorder
##' 1996-2025   Flow & Level Continuous  Recorder

##' Note that the June 2025 values seemed to have got updated on the website
##' when redownloading the data in October 2025, as shown up by a check in our
##' `data-raw/` code. See the NEWS for details.
##'
##' @format A tibble also of class `pacea_index` with columns:
##' \describe{
##'   \item{year:}{year of value}
##'   \item{month:}{month of value}
##'   \item{value:}{mean over that month or peak over the month, for
##'    `fraser_discharge_mean` and `fraser_discharge_peak`, respectively}
##' }
##' @author Andrew Edwards and Chris Rooper
##' @source Generated from running
##'   `data-raw/fraser-river/fraser-river-discharge.R`, which was adapted from
##'   code originally provided by Chris Rooper.
##' @examples
##' \dontrun{
##' fraser_discharge_mean
##' fraser_discharge_peak
##' plot(fraser_discharge_peak)
##' }
"fraser_discharge_mean"

##' @rdname fraser_discharge_mean
"fraser_discharge_peak"

##' Pacific Marine Fisheries Commission Major Areas
##'
##' Spatial polygons representing Pacific Marine Fisheries
##' Commission (PMFC) major management areas along the
##' British Columbia coast.
##'
##' The dataset includes a combined `sf` object (`pmfc_major`)
##' containing all 8 major areas, as well as individual `sf`
##' objects named according to their polygon IDs
##' (e.g., `pmfc_major_1`, `pmfc_major_8`). See `pmfc_major`
##' for list of IDs and the corresponding label or area name.
##'
##' Aliases are also available using the PMFC label designations:
##' `pmfc_major_1` (alias `pmfc_major_4b`), `pmfc_major_3` (alias `pmfc_major_3c`),
##' `pmfc_major_4` (alias `pmfc_major_3d`), `pmfc_major_5` (alias `pmfc_major_5a`),
##' `pmfc_major_6` (alias `pmfc_major_5b`), `pmfc_major_7` (alias `pmfc_major_5c`),
##' `pmfc_major_8` (alias `pmfc_major_5d`), and `pmfc_major_9` (alias `pmfc_major_5e`).
##'
##' @format An `sf` object containing polygon geometries
##'   in longitude/latitude coordinates (EPSG:4326).
##'
##' Attributes include:
##' \describe{
##'   \item{PID}{Original PBSmapping polygon identifier.}
##'   \item{major}{PMFC major area identifier.}
##'   \item{label}{PMFC alpha-numeric designation.}
##'   \item{name}{Geographic name of the PMFC major management area.}
##'   \item{X, Y}{Original label coordinates.}
##'   \item{geometry}{Polygon geometry.}
##' }
##'
##' @source `PBSdata` package.
##' Polygon data in use at Fisheries and Oceans Canada (Pacific region) for delimiting Pacific Marine Fisheries Commission (PMFC) major areas.
##' The international PMFC established areas along the North American Pacific coast from California to Alaska (Tagart 1991). These correspond roughly to reporting regions for the U.S. triennial surveys. They also fit into a Canadian scheme of dividing the coast into major areas, where Canadian areas 3–9 correspond to PMFC areas 3C, 3D, 5A, 5B, 5C, 5D, and 5E. The major areas have hierarchical breakdowns into minor areas and localities (Table 3.2, Fig. 3.2a, Schnute et al. 2001). The major areas cover the BC coast, and the minor areas simply cover the coast with a larger number of subdivisions. Based on historic fishing grounds, each minor area contains localities. These typically leave holes, so that a minor area can consist of various defined localities plus other regions. Each locality has a code number within the minor area, where 9 always means ‘other’, i.e., outside the identified localities. Another code 0 denotes an unknown locality, rather than 9. Simplified, majors cover the BC coast, so do minors, but localities do not.
##'
##' @examples
##' \dontrun{
##' library(sf)
##'
##' plot(st_geometry(pmfc_major))
##' plot(st_geometry(pmfc_major_1))
##' }
##'
##' @aliases pmfc_major_1 pmfc_major_3 pmfc_major_4 pmfc_major_5 pmfc_major_6 pmfc_major_7 pmfc_major_8 pmfc_major_9 pmfc_major_4b pmfc_major_3c pmfc_major_3d pmfc_major_5a pmfc_major_5b pmfc_major_5c pmfc_major_5d pmfc_major_5e
##'
"pmfc_major"

##' Pacific Marine Fisheries Commission Minor Areas
##'
##' Spatial polygons representing Pacific Marine Fisheries
##' Commission (PMFC) minor management areas along the
##' British Columbia coast.
##'
##' The dataset includes a combined `sf` object (`pmfc_minor`)
##' containing all 30 minor areas, as well as individual `sf`
##' objects named according to their polygon IDs
##' (e.g., `pmfc_minor_`). See `pmfc_minor` for list of
##' IDs and the corresponding label or area name.
##'
##' @format An `sf` object containing polygon geometries
##'   in longitude/latitude coordinates (EPSG:4326).
##'
##' Attributes include:
##' \describe{
##'   \item{PID}{Original PBSmapping polygon identifier.}
##'   \item{major}{Associated PMFC major area.}
##'   \item{minor}{PMFC minor area identifier.}
##'   \item{label}{Short label describing the minor area.}
##'   \item{name}{Geographic name of the PMFC minor management area.}
##'   \item{X, Y}{Original label coordinates.}
##'   \item{geometry}{Polygon geometry.}
##' }
##'
##' @source `PBSdata` package.
##' Polygon data in use at Fisheries and Oceans Canada (Pacific region) for delimiting Pacific Marine Fisheries Commission (PMFC) minor areas.
##' The international PMFC established areas along the North American Pacific coast from California to Alaska (Tagart 1991). These correspond roughly to reporting regions for the U.S. triennial surveys. They also fit into a Canadian scheme of dividing the coast into major areas, where Canadian areas 3–9 correspond to PMFC areas 3C, 3D, 5A, 5B, 5C, 5D, and 5E. The major areas have hierarchical breakdowns into minor areas and localities (Table 3.2, Fig. 3.2a, Schnute et al. 2001). The major areas cover the BC coast, and the minor areas simply cover the coast with a larger number of subdivisions. Based on historic fishing grounds, each minor area contains localities. These typically leave holes, so that a minor area can consist of various defined localities plus other regions. Each locality has a code number within the minor area, where 9 always means ‘other’, i.e., outside the identified localities. Another code 0 denotes an unknown locality, rather than 9. Simplified, majors cover the BC coast, so do minors, but localities do not.
##'
##' @examples
##' \dontrun{
##' library(sf)
##'
##' plot(st_geometry(pmfc_minor))
##' plot(st_geometry(pmfc_minor_1))
##' }
##'
##' @aliases pmfc_minor_1 pmfc_minor_2 pmfc_minor_3 pmfc_minor_4 pmfc_minor_5 pmfc_minor_6 pmfc_minor_7 pmfc_minor_8 pmfc_minor_9 pmfc_minor_11 pmfc_minor_12 pmfc_minor_13 pmfc_minor_14 pmfc_minor_15 pmfc_minor_16 pmfc_minor_17 pmfc_minor_18 pmfc_minor_19 pmfc_minor_20 pmfc_minor_21 pmfc_minor_23 pmfc_minor_24 pmfc_minor_25 pmfc_minor_26 pmfc_minor_27 pmfc_minor_28 pmfc_minor_29 pmfc_minor_31 pmfc_minor_34 pmfc_minor_35
##'
"pmfc_minor"

#' Sasquatch sf object for testing area options in code
#'
#' A simple features object of a sasquatch, maruading off the west coast of
#' Vancouver Island and in Queen Charlotte Sound.
#
#' @format A simple features polygon dataframe.
#' @examples
#' \dontrun{
#' sasquatch
#' plot(sasquatch)
#' p <- plot(oisst_month)
#' p + geom_sf(data = sasquatch,
#'             fill = NA,
#'             colour = "black",
#'             linewidth = 1)
#' # Extract SST within the sasquatch
#' sasquatch_sst <- oisst_month[sasquatch, ]
#' class(sasquatch_sst) <- class(oisst_month)    # will make a function for that,
#'    or an option in the plotting, at some point
#' plot(sasquatch_sst)    # full coastline, no sasquatch outline
#'
#' pp <- plot(sasquatch_sst)
#' pp + geom_sf(data = sasquatch,
#'              fill = NA,
#'              colour = "black",
#'              linewidth = 1)
#' # Can see that, as Kelsey explained, it's the centres of the SST squares that
#' # determine whether the square is considered part of the area or not.
#' }
#'
#' @source Generated from running `data-raw/areas/sasquatch.R"
"sasquatch"

#' Temporary PFMA Area 126 sf object for testing area options in code
#'
#' A simple features object of PFMA Area 126 to test code.

#' @format A simple features polygon dataframe.
#' @examples
#' \dontrun{
#' pfma_area_126_temp
#' plot(pfma_area_126_temp)    # just draws the polygon of the area
#' # Plot the latest OISST data plus draw the polygon of the area
#' p <- plot(oisst_month)
#'
#' p + geom_sf(data = pfma_area_126_temp,
#'             fill = NA,
#'             colour = "black",
#'             linewidth = 1)
#' }
#'
#' @source Generated from running `data-raw/areas/pfma-area-126-temp.R"
"pfma_area_126_temp"

