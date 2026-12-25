# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of the crop cuts in hdl:11529/10548306. All 414 yields and the data of the quadrats are the same.
# 10548306 is kept because it also has the household survey (372 of the 414 farms could be linked).
# The coordinates, elevation, and names of wards and villages are only in the file of this dataset.
# The script of 10548306 reads them from here, so that they are not lost. Only the barcodes are not used.

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (checked: field_size = measured with GPS here)
# grain_moisture: moisture of the grain sample, % (checked: yield_moisture)


carob_script <- function(path) {

"This data covers the crop aspect of the Agronomy Panel Survey (APS) implemented in 99 selected communities across 17 LGAs in 22 randomly selected 10km x 10 km sampling grids from Kano, Kaduna and Katsina States. The XLS file has tabs for Metadata, Variables, Data and Data history. (2017-12-07)"

issues <- "
	Two numbers of plant stands cannot be right for 25 m2: 3100 (KD01010206) and 2275 (KT03010105). They are set to NA.
	Also NA: 1 stand with 60 cobs (KT03061002), and three quadrats with 0 stands and no other data.
	The weight of the cobs of 10 quadrats is not possible given the number of cobs (more than 0.6 or less than 0.01 kg per cob);
	set to NA in fwy_cobs. These were 0.015 to 114.09 kg. They are not used for the yield.
	The number of cobs is not possible for two quadrats (2 and 12 cobs on 21 and 106 plants); set to NA.
	The yield is 10 times the grain of a sample of 10% of the cobs; the samples may not be exactly 10%.
	For about one third of the farms the grain is less than 25% or more than 90% of the weight of the cobs.
	The distances between plants of 116 and 230 cm are kept; most others are at most 84 cm.
	The names of the local government areas and the village boundaries are not given, only codes (e.g. KD01).
	The planting date is not known; the crop was harvested in September 2016.
"

notes <- "
	The names of the states Kano and Kaduna were swapped. KD is Kaduna, KN is Kano and KT is Katsina.
	The coordinates agree with that.
	seed_weight had the weight of the sample of grain (kg); removed.
	irrigated was FALSE, without a source; removed. N, P and K had no values; removed.
	d has the mean of up to three quadrats of 25 m2; the long table has the quadrats (rep).
	The yield is only known for the farm, not for the quadrats.
	The cobs were weighed fresh. The samples were dried in the sun, shelled, weighed and tested for moisture.
	The harvest date is the date of the survey (19 September to 1 October 2016).
	NOT PROCESSED: weight of the intercrop (species not known), weight of the samples of 10% of the cobs.
"

	uri <- "hdl:11529/11154"
	group <- "survey"

	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Shumirai Manzvera",
		carob_date = "2024-10-31",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95,
		design = NA
	)
	

	f <- ff[basename(ff) == "NG_APS_CC_Yield_2016.xlsx"]

	r <- carobiner::read.excel(f, sheet = "Data")

	d <- data.frame(
		record_id = 1:nrow(r),
		hhid = r$hhid,
		adm1 = carobiner::replace_values(r$state, c("KD", "KN", "KT"), c("Kaduna", "Kano", "Katsina")),
		adm2 = r$lga,
		adm3 = r$ward,
		location = r$village,
		elevation =r$`_gps_altitude`,
		longitude = r$`_gps_longitude`,
		latitude = r$`_gps_latitude`,
		yield= r$`12%_yield(kg/ha)`,
		yield_moisture=12,
		grain_moisture = r$avgmc,
		field_size = r$area_gps,
		field_size_farmer = r$area_est,
		plot_area = 25,
		crop_cut = TRUE,
		row_spacing=r$`rowdist(cm)`,
		plant_spacing=r$`plantdis(cm)`,
		trial_id=r$barcode_ccut
	)
	
	d$country <- "Nigeria"	
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- TRUE

	d$planting_date <- "2016"
	d$harvest_date <- as.character(as.Date(r$enum_date))
	d$elevation[d$elevation == 0] <- NA

	quad <- lapply(1:3, function(i) {
		data.frame(
			record_id = d$record_id,
			rep = i,
			stands = r[[paste0("q", i, "_stands")]],
			cobs = r[[paste0("q", i, "_ncobs")]],
			weight = r[[paste0("q", i, "_cobswgt1")]],
			intercrop = r[[paste0("q", i, "_intrcrpwgt")]]
		)
	})
	quad <- do.call(rbind, quad)
	# 2 and 12 cobs for 21 and 106 plant stands (KD02020505, KT03030602)
	quad$cobs[which(quad$cobs < quad$stands / 5)] <- NA
	quad$stands[which(quad$stands < 2 | quad$stands > 1000)] <- NA
	# weight per cob in kg
	w <- quad$weight / quad$cobs
	quad$weight[which(w > 0.6 | w < 0.01)] <- NA

	# from 25 m2 to ha
	dlong <- data.frame(
		record_id = quad$record_id,
		rep = quad$rep,
		plant_density = quad$stands * 400,
		cob_density = quad$cobs * 400,
		fwy_cobs = quad$weight * 400
	)
	# a weight larger than zero for the intercrop in any of the quadrats
	d$intercropped <- as.vector(tapply(quad$intercrop, quad$record_id, function(x) if (all(is.na(x))) NA else any(x > 0, na.rm=TRUE)))

	dm <- aggregate(dlong[, c("plant_density", "cob_density", "fwy_cobs")], dlong["record_id"], mean, na.rm=TRUE)
	d <- merge(d, dm, by="record_id")
	for (v in c("plant_density", "cob_density", "fwy_cobs")) d[[v]][is.nan(d[[v]])] <- NA
	dlong <- dlong[rowSums(!is.na(dlong[, 3:5])) > 0, ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
