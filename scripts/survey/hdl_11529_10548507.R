# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# social_category: caste group used by the government of India; General, OBC, SC, ST (checked: none)
# hh_farm_workers: number of household members that work in agriculture (checked: hh_size, hh_adult_men)
# farm_income_perc: share of the household income that comes from agriculture, % (checked: hh_income, hh_income_source)
# previous_harvest_date: date when the previous crop was harvested (checked: previous_crop)
# threshing_method: how the crop was threshed; manual, mechanized (checked: harvest_method)

## NEW VALUES
# profenofos, triazophos (insecticides; not in values_insecticides)

carob_script <- function(path) { 
  
"The objective of the Landscape Diagnostic Survey (LDS) for wheat is to bridge the existing data-gap around current production practices of wheat, and also to help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within a KVK (government extension system)  domain/district. Data has been collected from farmers largest wheat plot for winter season of 2018. Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet. (2019-12-31)"

issues <- "
	Two farms have 250 kg ZnSO4 on 0.13 ha (1977 kg/ha); their nutrient rates are set to NA (Zn was 801, S 405 kg/ha).
	One farm has 167 kg/ha boric acid (30 kg on the plot); B set to NA.
	Two sets of yields are mixed: crop cuts for 301 farms (crop_cut = TRUE) and farmer estimates for the others.
	For these 301 farms the crop cut is 5% higher than the farmer estimate (median ratio 1.05, correlation 0.67).
	One record in Jehanabad is a copy of another record; removed (7648 to 7647 records).
	The moisture of the yields reported by farmers is not known.
"

notes <- "
	Crop cuts are the mean of two quadrants of 4 m2, corrected to 14% moisture.
	The third quadrant has only zeros. It was included in the mean biomass, which was 1/3 too low; corrected.
	The biomass was not oven-dried; it is now fwy_total and not dmy_total.
	The land unit of each farmer was converted with the number of units per acre that the farmer gave.
	Fertilizer is the sum of the basal and top dressings. \"Other\" fertilizers with a known grade are now included.
	The interview dates are in interview_date. An Excel day number was one day off; corrected.
	The biomass, dates and rates are for the largest plot of the farmer; field_size is the size of that plot.
	The published coordinates are truncated; geo_uncertainty is therefore at least 1500 m (150 m with three decimals).
	A price of 12 to 25 was taken to be per kg and not per quintal.
	NOT PROCESSED: altitude (median 1 to 4 m, not credible), reasons for sowing delay, fertilizer sources and dates,
	irrigation decisions and growth stages, growth stage of drought and flood, soil health card, new management used.
"

	uri <- "hdl:11529/10548507"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		project="CSISA",
		publication= NA,
		data_organization = "CIMMYT;ICAR;IRRI;DRC;UNIQ;CU",
		data_type="survey", 
		response_vars = "yield",
		treatment_vars = "none",
		carob_contributor="Robert Hijmans; Effie Ochieng'",
		carob_date="2024-01-22",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		design = NA
	)
  	
	f <- ff[basename(ff) == "CSISA_IND_LDS_Whe_2018_Data.csv"]
	r <- read.csv(f)
	# one record is a copy of another record (all variables but the ID and time stamps are the same)
	r <- r[!duplicated(r[, setdiff(names(r), c("SubmissionDate", "deviceid", "start", "end", "uniqueID", "meta.instanceID", "KEY"))]), ]
	
	
	do_LCAS <- carobiner::get_function("do_LCAS", path, group)
	d <- do_LCAS(r)
	
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

