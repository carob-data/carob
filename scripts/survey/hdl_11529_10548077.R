# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Identifying high-yield low-emission pathways for the cereal production in South Asia

Household survey was conducted by International Maize and Wheat Improvement Centre (CIMMYT) as part of CGIAR research program on Climate Change Agriculture and Food Security (CCAFS) in Karnal district of Haryana state and Vaishali district of Bihar state in India. The overall aim is to identify high-yield low-emission development pathways in cereal production systems. To achieve this, specific objectives are as follows: (i) to identify various technologies and farm management practices that influence GHG emissions and (ii) to explore household socio-economic factors that determine the adoption of low-emission technologies and management practices at the farm level. The information collected through questionnaire was crop production, socio-economic and demographic conditions, climate risks in agriculture and adaptation and mitigation measures. The data presented was tillage and crop establishment methods, water management, crop type, N rate (kg/ha), yield (Mg/ha), CO2 emission (kgCO2e/ha), N2O (kgCO2e/ha), CH4 (kgCO2e/ha) and total GWP (kgCO2/ha).
"

issues <- "
	Water regime in the raw data is fully tied to tillage: all no-tillage records (also of wheat) are \"Rainfed, wet season\", all others \"Multiple drainage\".
	It looks like a model input and not like survey data, so irrigated was removed.
	Many reported coordinates of Karnal differ by 10-40 km within a village; only those outside the district were replaced.
	Not stated whether the yields are fresh or dry weight, nor the grain moisture.
"

notes <- "
	Paper: Sapkota et al. 2017 (https://pmc.ncbi.nlm.nih.gov/articles/PMC6054015); survey in 2013. ID is unique to a record; there is no household ID.
	The states were swapped in the raw data (Karnal in Bihar, Vaishali in Haryana); corrected, as Karnal is in Haryana.
	Coordinates outside the district (zeros, typing errors) were replaced by the median of the reported coordinates of that village.
	Soil pH, C, CEC, bulk density and texture were removed: the paper took them from a global soil map (Table 1), they were not measured.
	NOT PROCESSED: CO2, N2O, CH4 and total GHG emissions; these are estimates by the CCAFS-MOT model.
	MISSING: P and K fertilizer, variety, planting and harvest dates.
"

	uri <- "hdl:11529/10548077"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT", 
		publication = "doi:10.1007/s11027-017-9752-1",
		project = NA,
		carob_date = "2026-05-25",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield", 
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "GHG_emission - Dataset-1.xlsx"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		trial_id = as.character(r$ID),
		country = r$Country,
		adm1 = ifelse(r$District == "Karnal", "Haryana", "Bihar"),
		adm2 = r$District,
		location = carobiner::fix_name(r$Village, "title"),
		latitude = r$Lat,
		longitude = r$Lon,
		geo_from_source = TRUE,
		geo_source = as.character(NA),
		survey_year = 2013L,
		is_survey = TRUE, 
		on_farm = TRUE, 
		crop = gsub("rice_paddy", "rice", tolower(r$crop)),
		yield_part = "grain", 
		yield = r$yield,
		yield_isfresh = TRUE,
		land_prep_method = ifelse(r$tillage_level == "No tillage", "none", "conventional"),
		fertilizer_type = "DAP;urea",
		N_fertilizer = r$`total_N(inorg)`,
		N_organic = r$`total_n(org)`,
		OM_used = r$`total_n(org)` > 0,
		OM_type = ifelse(r$`total_n(org)` > 0, "farmyard manure", "none")
	)

	# coordinates that are not in the district
	karnal <- d$adm2 == "Karnal"
	bad <- ifelse(karnal, 
		d$latitude < 29.4 | d$latitude > 30.05 | d$longitude < 76.4 | d$longitude > 77.25,
		d$latitude < 25.5 | d$latitude > 26.05 | d$longitude < 85.05 | d$longitude > 85.7)
	village <- aggregate(cbind(lat, lon) ~ location, 
		data.frame(location=d$location, lat=d$latitude, lon=d$longitude)[!bad, ], median)
	i <- match(d$location[bad], village$location)
	d$latitude[bad] <- village$lat[i]
	d$longitude[bad] <- village$lon[i]
	d$geo_from_source[bad] <- FALSE
	d$geo_source[bad] <- "median of the coordinates reported for the village"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
