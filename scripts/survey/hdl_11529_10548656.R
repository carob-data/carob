# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# social_category: caste group used by the government of India; General, OBC, SC, ST (checked: none)
# hh_farm_workers: number of household members that work in agriculture (checked: hh_size, hh_adult_men)
# farm_income_perc: share of the household income that comes from agriculture, % (checked: hh_income, hh_income_source)
# previous_harvest_date: date when the previous crop was harvested (checked: previous_crop)
# threshing_method: how the crop was threshed; manual, mechanized (checked: harvest_method)

## NEW VALUES
# oxadiargyl (herbicide); phosphamidon, profenofos, thiodicarb, triazophos (insecticides)

carob_script <- function(path) {

"Landscape Diagnostic Survey (LDS) data contains current rice production practices of rice applied by 8,355 farmers in eight states of India. The objective of collecting this data is to bridge the existing data-gap and to generate data-based evidence that can help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within a KVK (government extension system) domain/district. Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on rice establishment, fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet. (2021-12-01)"

issues <- "
	194 records are a copy of another record: all variables except the ID are the same. Removed (8355 to 8161 records).
	They are from Raipur (173), Kanker (20) and Uttar Dinajpur (1).
	Fertilizer products add up to 2002 to 12232 kg/ha for 8 farms (99% of the farms are below 1065 kg/ha).
	All their nutrient rates are set to NA. They were up to N 5419, P 414, K 205, S 664 and Zn 1351 kg/ha.
	About 100 farms, most in Andhra Pradesh and West Bengal, have 1000 to 2000 kg/ha in up to four applications; kept.
	Zn and S are also NA for two farms with 1112 and 395 kg/ha ZnSO4 (Zn 450 and 160 kg/ha).
	Farmyard manure in Andhra Pradesh has a median of 20 per plot, against 500 to 6000 kg in the other states.
	The unit cannot be kg for most of these farmers (perhaps tonnes or loads); the 662 amounts are set to NA.
	Market distances of 1200 and 1250 km are set to NA; the others are at most 70 km.
	Crop prices of 2 to 250 and of 17352 INR per quintal are set to NA; the others are 950 to 5000.
	One well is 4000 feet deep (probably 400); set to NA.
	The moisture of the yield is not known; it is a farmer estimate.
	One record in Fatehpur (Maldah) has no coordinates; it was given those of other farms in the village.
	Free text names of pesticides that could not be identified are \"unknown\".
"

notes <- "
	120 farms with a \"Gromor\" or ammonium fertilizer without a grade have NA for N, P, K and S.
	For 417 farms in Haryana the interview and harvest dates are 0 in the raw data; NA.
	The land unit of each farmer was converted with the number of units per acre that the farmer gave.
	Fertilizer is the sum of the basal and top dressings. \"Other\" fertilizers with a known grade are now included.
	The interview dates are in interview_date. An Excel day number was one day off; corrected.
	The biomass, dates and rates are for the largest plot of the farmer; field_size is the size of that plot.
	The published coordinates are truncated; geo_uncertainty is therefore at least 1500 m (150 m with three decimals).
	A price of 12 to 25 was taken to be per kg and not per quintal.
	NOT PROCESSED: altitude (median 1 to 4 m, not credible), reasons for sowing delay, fertilizer sources and dates,
	irrigation decisions and growth stages, growth stage of drought and flood, soil health card, new management used.
"

	uri <- "hdl:11529/10548656"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		project="CSISA",
		publication= NA,
		data_organization = "CIMMYT;ICAR;IRRI;DRC;CU",
		data_type="survey",
		response_vars = "yield",
		treatment_vars = "none",
		carob_contributor="Robert Hijmans",
		carob_date="2024-01-27",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		design = NA
	)

	f <- ff[basename(ff)=="CSISA_IND_LDS_Rice_2018_Data.csv"]
	r <- read.csv(f, na.strings=c("", "NA"))
	r <- carobiner::change_names(r, c("X", "X.1"), c("O.largestPlotGPS.Latitude", "O.largestPlotGPS.Longitude"))

	# 194 records are a copy of another record (all variables but the ID are the same)
	r <- r[!duplicated(r[, setdiff(names(r), c("uniqueID", "meta.instanceID", "KEY"))]), ]

	do_LCAS <- carobiner::get_function("do_LCAS", path, group)
	d <- do_LCAS(r)

	# the unit is not clear in Andhra Pradesh, see issues
	d$OM_amount[d$adm1 == "Andhra Pradesh"] <- NA

	# Only one Fatehpur record (Harischandrapur II, Maldah, West Bengal) has missing GPS;
	# impute from the other observations of the same village ("Fatepur") in Harischandrapur II.
	i <- is.na(d$longitude) & d$location == "Fatehpur" & d$adm2 == "Maldah"
	d$longitude[i] <- 87.861
	d$latitude[i] <- 25.305
	d$geo_from_source[i] <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

