# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# livestock_units: livestock owned by the household (tropical livestock units)
# farming_experience: number of years of farming experience
# extension_visits: number of visits by an extension agent in the last season
# extension_distance: distance from the household to the nearest extension office (km)

carob_script <- function(path) {

"
Household Survey Data on climate resilient cowpea variety

N2AFRICA is a large scale, science-based “research-in-development” project focused on putting nitrogen fixation to work for smallholder farmers growing legume crops in Africa.
"

issues <- "
	The year of the survey is not given.
	The unit of the rainfall is not given. It may be the mean in mm per day, but the period is unknown.
	Dusu village has a very different climate (hot, no rain); it seems to be for another period.
	More than 60 households have coordinates that are over 0.1 degree from the others in the village.
	For 20 of the 60 households in Ghuma these are all in one other place.
	It is not known if cowpea was intercropped, or if fertilizer was used.
"

notes <- "
	The GPS coordinates are degrees and decimal minutes without a separator (1030.5 is 10 degrees and 30.5 minutes).
	Latitude and longitude are swapped for most households.
	Coordinates outside the three districts were replaced with the median for the village.
	The mean maximum temperature of 1.55 in Filin Jirgi is the variation of the rainfall; not used.
	Solar radiation was converted from MJ m-2 day-1 (values of about 21) to J s-1 m-2.
	Altitude is swapped with the waypoint number for some households. Values above 2000 are in feet.
	Altitudes below 250 are waypoint numbers; not used.
	field_size is the area of cowpea of the household; the yield is the harvest divided by that area.
	The improved varieties are climate-resilient varieties. Their names are not given.
	Age, sex and education are for the head of the household.
	market_distance is the distance to the nearest seed market.
	cooperative_member is TRUE if the household head is a member of any association.
	NOT PROCESSED
	mean_rainfall, and the coefficients of variation of the weather variables
	expenditure on food and other items: the period is not given
	perception of drought tolerance and soil improvement; quality of the roof and floor of the house
"

	uri <- "doi:10.25502/x9gm-b461/d"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1007/s10668-025-06369-z",
		project = "N2Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Kudzaishe M. Muzata",
		carob_date = "2026-10-21",
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		carob_effort = 6
	)

	f1 <- ff[basename(ff) == "borno-project-cowpea-data.csv"]
	r1 <- read.csv(f1, na.strings = c("", "NA"))

	d <- data.frame(
		trial_id = as.character(r1$ID),
		hhid = as.character(r1$ID),
		country = "Nigeria",
		adm1 = "Borno",
		adm2 = trimws(r1$local_govt),
		location = trimws(r1$village),
		hh_size = r1$hholdsize,
		age = r1$hhh_age,
		sex = ifelse(r1$hhh_gender == 1, "male", "female"),
		education_years = r1$hhh_edu_yrs,
		farming_experience = r1$farming_experience,
		hh_income_source = ifelse(r1$nonfarm_inc_source == 1, "farm;nonfarm", "farm"),
		livestock_units = r1$tlu,
		cooperative_member = r1$mem_assoc == 1,
		credit_access = r1$access_credit == 1,
		market_distance = r1$dist_seed_mkt,
		extension_distance = r1$dist_ext_office,
		extension_visits = r1$num_ext_visits,
		crop = "cowpea",
		variety_type = ifelse(r1$adopt_improved_cowpea == 1, "improved", "local"),
		field_size = r1$farmsize,
		yield = r1$cowpea_output_ha,
		yield_part = "seed",
		yield_isfresh = TRUE,
		pesticide_cost = r1$pesticide_cost_ha,
		currency = "NGN",
		tmax = ifelse(r1$mean_max_temp < 10, NA, r1$mean_max_temp),
		tmin = r1$mean_min_temp,
		irad = r1$mean_srad / 0.0864,
		on_farm = TRUE,
		is_survey = TRUE
	)

	# coordinates; latitude is between 10 and 11 degrees, and longitude is above 11
	dm2dd <- function(x) {
		x %/% 100 + (x %% 100) / 60
	}
	swapped <- r1$gps_lon < 1100
	d$longitude <- dm2dd(ifelse(swapped, r1$gps_lat, r1$gps_lon))
	d$latitude <- dm2dd(ifelse(swapped, r1$gps_lon, r1$gps_lat))
	vlon <- ave(d$longitude, d$location, FUN = median)
	vlat <- ave(d$latitude, d$location, FUN = median)
	i <- d$longitude < 11.7 | d$longitude > 12.35 | d$latitude < 10.2 | d$latitude > 10.8
	d$longitude[i] <- vlon[i]
	d$latitude[i] <- vlat[i]
	d$geo_from_source <- !i
	d$geo_uncertainty <- ifelse(i, 10000, NA)
	d$geo_source <- ifelse(i, "median of the other households in the village", NA)

	alt <- r1$gps_alt
	i <- alt < 250 & r1$gps_waypoint > 500
	alt[i] <- r1$gps_waypoint[i]
	alt <- ifelse(alt > 2000, alt * 0.3048, alt)
	d$elevation <- ifelse(alt < 250, NA, round(alt))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
