# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (checked: field_size = measured with GPS here)

carob_script <- function(path) {

"
TZ TAMASA APS 2016  pigeon peas Yield MetaData

Survey at multiple locations in Tanzania  (600 to 2100 m)  to establish baseline yields at farm level.
"

issues <- "
	The title says 2016, but the sample codes (TZ17APS) and the file name say 2017; harvest_date is 2017.
	Dry weight of the sample is missing for 9 quadrats (S08020103, S08020301, N04040103); only the fresh weight is given.
	Biomass seems to be of the stalks (\"PpS\"); it is not stated whether pods and grain are included.
"

notes <- "
	Only quadrats with a crop cut are used (361). The other 1376 records are of fields without pigeon pea, and have no data.
	One record per quadrat (25 m2, rep), up to 3 per farm. The household is hhid and trial_id.
	Household code S08010301 is used for two farms; the one at 808 m was renamed S08010301_2.
	trial_id had the names of the farmers; removed.
	Region, district and ward are codes in the raw data; names are from hdl:11529/10548235. location_id is the ward code.
	Areas are in acres; converted to ha, and to field_size and not farmland.
	The moisture in the raw data is of the fresh biomass sample; removed from yield_moisture as there is no grain yield.
	Pigeon pea is intercropped with maize; maize yield and stover are in hdl:11529/10548242 and 10548237.
	hhid and rep are the key to merge with these. hhid is the key for the soil data in hdl:11529/10548153 (all 123 farms).
	NOT PROCESSED: weight of the sample of three plants; it is used to compute the fresh weight.
"

	uri <- "hdl:11529/10548236"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		related_to = "soil:hdl_11529_10548153;survey:hdl_11529_10548242;survey:hdl_11529_10548237",
		project = "TAMASA",
		carob_date = "2026-05-20",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "dmy_total", 
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "TZ_TAMASA_APS_2017_PP_Biomass_Yield_MetaData_V2.xlsx"]
	r <- carobiner::read.excel(f, sheet="Corrected-Raw-Data")
	r <- r[(r$Country %in% "Tanzania") & (r$Cropcut_present %in% "Yes"), ]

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
		latitude = r$Latitude,
		longitude = r$Longitude,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		hhid = r$HHID,
		rep = as.integer(substr(r$QID, 2, 2)),
		sample_id = r$PpSSID,
		is_survey = TRUE, 
		on_farm = TRUE, 
		crop_cut = TRUE,
		plot_area = 25,
		field_size = as.numeric(r$`Area by GPS`) * 0.40468564, # acres to ha
		field_size_farmer = r$`Area by Farmer_est` * 0.40468564,
		harvest_date = "2017",
		crop = "pigeon pea",
		intercrops = "maize",
		# from 25 m2 to 1 ha
		plant_density = r$`Plant stand` * 400,
		fwy_total = r$`Total FWT Pp stalk_Qdt` * 400,
		dmy_total = r$`Biomass dry weight (kg/ha)`,
		yield_part = "none", 
		yield = as.numeric(NA)
	)
	d$hhid[d$hhid == "S08010301" & d$elevation < 820] <- "S08010301_2"
	d$trial_id <- d$hhid

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
