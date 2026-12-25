# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (checked: field_size = measured with GPS here)

carob_script <- function(path) {

"TAMASA Agronomy Panel Survey 2016/17 Season. This file contains the maize grain yield from approximately 578 maize fields in the Southern Highlands, Northern and Eastern Zones of Tanzania in collected May-August 2017. Maize grain yield data can be linked to associated maize yield and soil by the common HHID."

issues <- "
	The yield in the raw data was \"adjusted\" with dry grain * 12.5 / moisture of the cobs. That is not a moisture correction.
	It gives very low yields for cobs that were wet at harvest. Here yield is dry grain / 0.875 (12.5% moisture).
	The median yield goes from 2481 to 2949 kg/ha, and the yields of wet cobs become up to 8 times higher.
	In 12 quadrats the grain sample is heavier than the dry cobs; yield was set to NA. Others have shelling percentages below 40; kept.
	Many cobs in the south were cut green (moisture above 50%); these yields may be lower than at maturity.
"

notes <- "
	The column names from FarmID 2016 to Dry Wt of Cobs SS are shifted; fixed by position. The columns have no empty cells in between.
	Coordinates of the shifted columns match those of the same households in 2016 (hdl:11529/10548235; median distance 40 m).
	One record per quadrat (25 m2, rep), up to 3 per farm. The household is hhid and trial_id (it was \"-\" for all).
	Household code S08010301 is used for two farms; the one with 1 acre was renamed S08010301_2.
	Region, district and ward are codes in the raw data; names are from hdl:11529/10548235. location_id is the ward code.
	5 quadrats without coordinates have the mean of the other quadrats of the household.
	Areas are in acres; converted to ha.
	Data were collected from May to August 2017; the planting (May 2016) and harvest (December 2016) dates were wrong.
	738 records without a grain yield were removed; most have no crop cut.
	Stover is in hdl:11529/10548237 and pigeon pea in hdl:11529/10548236; hhid and rep are the key to merge with these.
	hhid is the key for the soil data in hdl:11529/10548153: all 343 farms have soil data, but 13 are more than 1 km away.
	NOT PROCESSED: comments by the enumerators (soil depth, no fertilizer used, armyworm, striga) on some farms.
	MISSING: planting date, variety, fertilizer.
"

	uri <- "hdl:11529/10548242"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project = "TAMASA",
		publication = NA,
		related_to = "soil:hdl_11529_10548153;survey:hdl_11529_10548237;survey:hdl_11529_10548236",
		data_organization = "CIMMYT",
		carob_contributor = "Eduardo Garcia Bendito",
		carob_date = "2021-09-17",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		design = NA,
		data_type = "crop-cuts",
		response_vars = "yield",
		treatment_vars = "none"
	)

	f <- ff[basename(ff) == "TAMASA_TZ_APS_2017_CC_MaizeYield.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Raw data", n_max = 1738)

	# the names of columns 10 to 24 are shifted by one or two positions
	names(r)[10:24] <- c("pull_name", "QID", "sample_id", "latitude", "longitude", "elevation", 
		"acres_farmer", "acres_GPS", "cropcut", "plants", "cobs", "cobs_fresh", "sample_fresh", "sample_dry", "sample_cobs")
	r <- r[r$Country %in% "Tanzania", ]

	# names of the codes, from the household codes in hdl:11529/10548235
	adm1 <- c(N01="Arusha", N03="Kilimanjaro", N04="Manyara", S02="Iringa", S05="Mbeya", 
		S06="Njombe", S07="Rukwa", S08="Ruvuma", S09="Songwe")
	adm2 <- c(N0101="Arumeru", N0102="Karatu", N0103="Monduli", N0301="Hai", N0302="Moshi Rural", 
		N0303="Mwanga", N0304="Rombo", N0305="Siha", N0401="Babati", N0402="Hanang", N0403="Kiteto", 
		N0404="Mbulu", S0201="Iringa Rural", S0202="Kilolo", S0203="Mufindi", S0501="Mbeya Rural", 
		S0601="Ludewa", S0602="Njombe Urban", S0603="Wanging'ombe", S0701="Nkasi", 
		S0702="Sumbawanga Rural", S0801="Namtumbo", S0802="Songea Rural", S0901="Mbozi", S0902="Momba")

	d <- data.frame(
		country = r$Country,
		region = ifelse(r$Zone == "N", "Northern", "Southern Highlands"),
		adm1 = adm1[r$Region],
		adm2 = adm2[r$District],
		location_id = r$Ward,
		latitude = as.numeric(r$latitude),
		longitude = as.numeric(r$longitude),
		elevation = as.numeric(r$elevation),
		geo_from_source = TRUE,
		geo_source = as.character(NA),
		hhid = r$HHID,
		rep = as.integer(substr(r$QID, 2, 2)),
		sample_id = r$sample_id,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = TRUE,
		plot_area = 25,
		field_size = as.numeric(r$acres_GPS) * 0.40468564, # acres to ha
		field_size_farmer = as.numeric(r$acres_farmer) * 0.40468564,
		harvest_date = "2017",
		crop = "maize",
		# from 25 m2 to 1 ha
		plant_density = as.numeric(r$plants) * 400,
		cob_density = as.numeric(r$cobs) * 400,
		fwy_cobs = as.numeric(r$cobs_fresh) * 400,
		shelling_percentage = as.numeric(r$`Sheliing Factor`) * 100,
		yield_part = "grain",
		yield = as.numeric(r$`Grain dry weight (kg/25m2)`) / 0.875 * 400,
		yield_isfresh = TRUE,
		yield_moisture = 12.5
	)
	d$hhid[d$hhid == "S08010301" & r$acres_farmer %in% 1] <- "S08010301_2"
	d$trial_id <- d$hhid

	# grain that is heavier than the cobs
	bad <- which(d$shelling_percentage > 100)
	d$yield[bad] <- NA
	d$shelling_percentage[bad] <- NA

	# missing coordinates: use the other quadrats of the household
	i <- which(is.na(d$longitude))
	d$latitude[i] <- tapply(d$latitude, d$hhid, mean, na.rm=TRUE)[d$hhid[i]]
	d$longitude[i] <- tapply(d$longitude, d$hhid, mean, na.rm=TRUE)[d$hhid[i]]
	d$elevation[i] <- tapply(d$elevation, d$hhid, mean, na.rm=TRUE)[d$hhid[i]]
	i <- i[!is.na(d$longitude[i])]
	d$geo_from_source[i] <- FALSE
	d$geo_source[i] <- "mean of the other quadrats of the household"

	d <- d[!is.na(r$`Grain dry weight (kg/25m2)`), ]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
