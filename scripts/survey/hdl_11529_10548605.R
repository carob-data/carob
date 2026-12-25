# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# social_category: caste group used by the government of India; General, OBC, SC, ST (checked: none)
# hh_farm_workers: number of household members that work in agriculture (checked: hh_size, hh_adult_men)
# farm_income_perc: share of the household income that comes from agriculture, % (checked: hh_income, hh_income_source)
# previous_harvest_date: date when the previous crop was harvested (checked: previous_crop)
# threshing_method: how the crop was threshed; manual, mechanized (checked: harvest_method)

## NEW VALUES
# oxadiargyl (herbicide); phosphamidon, profenofos, triazophos (insecticides)

carob_script <- function(path) { 
  
"
Landscape Diagnostic Survey (LDS) for rice contains farmer's data on current production practices they applied for cultivating rice during 2017 monsoon season. The dataset contains 6857 farmers’ information captured from Bihar, Uttar Pradesh and Odisha states from eastern part of India. The objective of collecting this data is to bridge the existing data-gap and to generate data-based evidence that can help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within a KVK (government extension system) domain/district. Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on rice establishment, fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet. (2021-08-05)"

issues <- "
	One record (Jasauli, Kotwa, East Champaran) has coordinates 10.31, 79.15 in Tamil Nadu. It was given the location
	of the village in the Bihar wetland inventory (26.45932, 84.80918), with geo_uncertainty = 3000 m.
	Three yields were 432, 247 and 122 t/ha. The tonnes per hectare in the raw data are 4.38, 2.50 and 1.25:
	two amounts were 100 times too high (kg instead of quintal), and one plot is 100 Guntha and not 1. Corrected accordingly.
	The moisture of the yield is not known; it is a farmer estimate.
"

notes <- "
	Farmers with a \"Gromor\" fertilizer without a grade have NA for N, P, K and S.
	The land unit of each farmer was converted with the number of units per acre that the farmer gave.
	Fertilizer is the sum of the basal and top dressings. \"Other\" fertilizers with a known grade are now included.
	The interview dates are in interview_date. An Excel day number was one day off; corrected.
	The biomass, dates and rates are for the largest plot of the farmer; field_size is the size of that plot.
	The published coordinates are truncated; geo_uncertainty is therefore at least 1500 m (150 m with three decimals).
	A price of 12 to 25 was taken to be per kg and not per quintal.
	NOT PROCESSED: altitude (median 1 to 4 m, not credible), reasons for sowing delay, fertilizer sources and dates,
	irrigation decisions and growth stages, growth stage of drought and flood, soil health card, new management used.
"

	uri <- "hdl:11529/10548605"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		project="CSISA",
		publication= NA,
		data_organization = "CIMMYT;CIMMYT;IRRI;ICAR;DRC;UNIQ;CU",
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
  
	f <- ff[basename(ff)=="CSISA_IND_LDS_Rice_2017_Data.csv"]
	r <- read.csv(f)


	# 1050 and 400 quintal on 0.6 and 0.4 acre; the source has 4.38 and 2.50 t/ha
	i <- r$L.q606_largestPlotYieldQUNITAL %in% c(1050, 400) & r$C.q301_LLU == "Guntha" & r$C.q305_cropLargestArea < 20
	r$L.q606_largestPlotYieldQUNITAL[i] <- r$L.q606_largestPlotYieldQUNITAL[i] / 100
	# 9 quintal on 1 Guntha, of 100 with the crop; the source has 1.25 t/ha, as for 100 Guntha
	i <- r$C.q301_LLU == "Guntha" & r$C.q302_acreConv == 55 & r$C.q305_cropLargestArea == 1 & r$C.q304_cropCultLand == 100
	r$C.q305_cropLargestArea[i] <- 100

	do_LCAS <- carobiner::get_function("do_LCAS", path, group)
	d <- do_LCAS(r)
  
	# Jasauli, Kotwa, East Champaran (Bihar) has 10.31, 79.15 in source (Tamil Nadu); replaced with village location
	# Bihar wetland inventory, Jasauli village, Kotwa block: https://betastate.bihar.gov.in/forest/ImagesNew/East%20Champaran.pdf
	# consistent with the 6 other Jasauli farms in the survey (26.46-26.48, 84.79-84.83)
	if (is.null(d$geo_from_source)) d$geo_from_source <- TRUE
	i <- which(d$latitude == 10.31 & d$longitude == 79.15)
	d$latitude[i] <- 26.45932
	d$longitude[i] <- 84.80918
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty[i] <- 3000 # village-level point; Jasauli covers ~13.5 km2 and survey farms spread ~4 km
	
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

