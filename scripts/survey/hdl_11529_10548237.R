# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (checked: field_size = measured with GPS here)

carob_script <- function(path) {

"
TZ TAMASA APS 2017 MZ Biomass Yield MetaData

Survey at multiple locations in Tanzania  (680 to 2100 m)  to establish baseline biomass yields at farm level.
"

issues <- "
	Field N04010201 has plants but a stover weight of 0.
	In 21 quadrats without a dry sample weight, the \"dry\" biomass in the raw data is the fresh weight.
	dmy_residue was set to NA for these (N04040103, S08020102, S08020207, S08020305, S09020108, S09020301, S09020306).
	Some fields were cut when the maize was still green (see the comments in the raw data).
"

notes <- "
	The biomass is maize stover, so it is now dmy_residue and not dmy_total. fwy_residue was added.
	Only quadrats with a crop cut are used. The other records have no data and were removed.
	One record per quadrat (25 m2, rep), up to 3 per farm. The household is hhid and trial_id.
	Household code S08010301 is used for two farms; the one at 808 m was renamed S08010301_2.
	Region, district and ward are codes in the raw data; names are from hdl:11529/10548235. location_id is the ward code.
	12 quadrats of 4 farms without coordinates were dropped before; they are now kept.
	Areas are in acres; converted to ha, and to field_size and not farmland.
	The moisture in the raw data is of the fresh stover sample; removed from yield_moisture as there is no grain yield.
	Maize grain yield is in hdl:11529/10548242, and pigeon pea biomass in hdl:11529/10548236.
	hhid and rep are the key to merge with these. hhid is the key for the soil data in hdl:11529/10548153 (all 348 farms).
"

	uri <- "hdl:11529/10548237"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		related_to = "soil:hdl_11529_10548153;survey:hdl_11529_10548242;survey:hdl_11529_10548236",
		project = "TAMASA",
		carob_date = "2026-05-21",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "dmy_residue", 
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "TZ_TAMASA_APS_2017_MZ_Biomass_Yield_MetaData.xlsx"]
	r <- carobiner::read.excel(f, sheet="Corrected-Raw-Data", na = c("", "n/a", "`"))
	r <- r[(r$Country %in% "Tanzania") & !is.na(r$`Total Stover wt`), ]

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
		sample_id = r$MzSSID,
		is_survey = TRUE, 
		on_farm = TRUE, 
		crop_cut = TRUE,
		plot_area = 25,
		field_size = r$`Area by GPS` * 0.40468564, # acres to ha
		field_size_farmer = r$`Area by Farmer_est` * 0.40468564,
		harvest_date = "2017",
		crop = "maize",
		# from 25 m2 to 1 ha
		plant_density = r$`Plant stand` * 400,
		fwy_residue = r$`Total Stover wt` * 400,
		dmy_residue = ifelse(is.na(r$`MC (%)`), NA, r$`Biomass dry weight (kg/ha)`),
		yield_part = "none", 
		yield = as.numeric(NA)
	)
	d$hhid[d$hhid == "S08010301" & d$elevation %in% 808.4] <- "S08010301_2"
	d$trial_id <- d$hhid

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
