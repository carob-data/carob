# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/10548235, which has the same crop cuts of 2016. Of the 1838 rows here, 1834 are the same.
#   1 row (S02020308 quadrat 1) has a dry weight that gives a yield of 635 kg/ha here and of 2607 there
#   3 rows are a repeat of the quadrats of N01010304 (same sample codes) with other dry weights
# 10548235 is kept because its household codes are better. The codes differ for 62 farms, and those of 10548235 fit the
# coordinates of the same households in 2017 (hdl:11529/10548242) better. They are needed to merge with the soil data.
# Nothing is lost, except for the alternative dry weights of these 4 rows.

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (checked: field_size = measured with GPS here)

carob_script <- function(path) {

"Description: Survey at multiple locations in Tanzania (600 to 2100 m) to establish baseline yields at farm level. (2016)"

issues <- "
	The same data are in hdl:11529/10548235. S02020308 quadrat 1 has 635 kg/ha here and 2607 kg/ha there.
	The household codes of the two files differ for 62 farms. The codes of 10548235 fit the 2017 coordinates better.
	Quadrat 2 is reported twice, with different yields, for S09010204 and 1605231701.
	Codes S08020207 and N03020202 are used for two farms; the second got \"_2\".
	Shelling percentage of N04040106 Q1 is 18; the yield (758 kg/ha) is probably too low.
"

notes <- "
	One record per quadrat (25 m2, rep), up to 3 per farm. The household is hhid and trial_id.
	Zone is not an administrative unit; it is now in region, and region, district and ward moved up one level.
	Areas are in acres; converted to ha. Yield is adjusted to 12.5% moisture.
	The household codes link to the 2017 data in hdl:11529/10548236, 10548237 and 10548242.
	May to December 2016 is the period of the project activity in the metadata; not used as planting and harvest date.
	496 quadrats without a crop cut have no data and were removed.
	MISSING: planting date, variety, fertilizer.
"

	uri <- "hdl:11529/10548220"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		project = "TAMASA",
		publication = NA,
		data_organization = "CIMMYT",
		carob_contributor = "Fredy Chimire",
		carob_date = "2024-04-06",
		design = NA,
		data_type = "crop-cuts",
		response_vars = "yield",
		treatment_vars = "none",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "TZ_TAMASA_APS_2016_Yield_MetaData.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Corrected-Raw-Data", n_max=1840)
	# the summary rows below the data have no country
	r <- r[r$Country %in% "Tanzania", ]

	d <- data.frame(
		country = r$Country,
		region = r$Zone,
		adm1 = r$Region,
		adm2 = gsub("_", " ", r$District),
		adm3 = r$Ward,
		location = r$Village,
		site = r$Hamlet,
		latitude = r$Latitude,
		longitude = r$Longitude,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		hhid = r$FarmID,
		# "Q1 (Rotten)" is quadrat 1
		rep = as.integer(substr(r$QID, 2, 2)),
		sample_id = r$`QRcode Cobs`,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = r$Cropcut_present == "yes",
		plot_area = 25,
		field_size = as.numeric(r$`Area by GPS`) * 0.40468564, # acres to ha
		field_size_farmer = as.numeric(r$`Area by Farmer_est`) * 0.40468564,
		harvest_date = "2016",
		crop = "maize",
		# from 25 m2 to 1 ha
		plant_density = as.numeric(r$`Plant stands`) * 400,
		cob_density = as.numeric(r$`Total Number of Cobs`) * 400,
		fwy_cobs = as.numeric(r$`Total Cob wt`) * 400,
		shelling_percentage = as.numeric(r$`Sheliing Factor`) * 100,
		yield_part = "grain",
		yield = as.numeric(r$`Grain yield (kg/ha@12.5%)`),
		yield_isfresh = TRUE,
		yield_moisture = 12.5
	)
	i <- is.na(d$hhid)
	d$hhid[i] <- as.character(r$HHID[i])
	# two codes that are used for two farms
	d$hhid[d$hhid == "S08020207" & round(d$latitude, 4) == -10.5764] <- "S08020207_2"
	d$hhid[d$hhid == "N03020202" & d$location == "Ngasini"] <- "N03020202_2"
	d$trial_id <- d$hhid

	# quadrats without a crop cut have no data
	d <- d[!is.na(d$yield), ]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
