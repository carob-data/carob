# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# valley_development: water control in the inland valley ("Smart-Valleys" or "none")
# herbicide_type: selective and/or total (non-selective) herbicide
# disease_control: were diseases controlled?

carob_script <- function(path) {

"
Multi-country Dataset of Agronomic, Soil, and Climatic Drivers of Rice yield in Smart-Valleys Systems and Adjacent Non-Developed Inland Valleys Systems

This dataset contains agronomic, environmental, soil, management, and climatic data collected from inland valley rice production systems across multiple countries in West Africa under the Smart-Valleys approach. The dataset includes information from both Smart-Valleys-developed sites and adjacent non-developed inland valleys, enabling comparative analyses of rice productivity and system performance. Variables comprise rice grain yield, fertilizer application rates and timing, crop management practices, disease control, soil physicochemical properties, seasonal rainfall characteristics, temperature, and other environmental indicators influencing rice production. The dataset was compiled from multi-year field observations and surveys conducted across diverse agroecological conditions to assess the drivers of yield variability and the effectiveness of low-cost water control technologies in inland valleys. It supports research on climate-smart agriculture, sustainable intensification, land and water management, yield gap analysis, and adaptation strategies for improving rice productivity, resilience, and food security in sub-Saharan Africa.
"

issues <- "
	For 25 sites (19 in Benin and 6 in Togo, 2018) the yield without Smart-Valleys is exactly 0.5567 times the yield with Smart-Valleys. These yields were computed, not observed, and are not included.
	There is one set of management variables for each pair of yields. The source does not say if they also apply to the valleys that were not developed. They are only used for Smart-Valleys.
	The yields with Smart-Valleys of the 18 sites with a code that starts with 'tgpe' (Togo) are between 7.5 and 10 t/ha, with no fertilizer (0.15 kg/ha of N for one site). This is very high. Kept as reported.
	Six names of inland valleys have unreadable characters, shown as '?'.
"

notes <- "
	trial_id is the inland valley (site) and year, with and without Smart-Valleys.
	Fertilizer P and K in the source are P2O5 and K2O. They are always equal, and 63 of the 183 fertilized fields have 200 kg/ha of NPK 15-15-15 with P2O5 = K2O = 30. The rest of N is mostly a round amount of urea (e.g. 50, 100 or 150 kg/ha).
	In Côte d'Ivoire there are 4 or 5 records with Smart-Valleys for each site (M'Bé, Loka) and year, but only one yield without. That yield is repeated in the source and is included once.
	For Loka that yield is not the same for all records of a year: the five values are for 5, 5, 5, 4 and 4 records in the order of the rows, but there were 4, 4, 5, 5 and 5 records in 2020 to 2024. The most common value of each year was used (1.84, 2.33, 2.45, 5.13 and 5.85 t/ha).
	Inland valley code tgka07 is used twice in the source; the second one (ID 182) was changed to the missing code tgka08.
	NOT PROCESSED
	Soil properties: these are not measured. They have the discrete values of the iSDAsoil map (10 * log(x + 1) is an integer for N, P, K, Ca and organic C).
	Rainfall, temperature, radiation and relative humidity: these are from gridded weather data (only 47 different values, radiation in J/m2).
"

	uri <- "doi:10.5281/zenodo.20345853"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		data_organization = "AfricaRice",
		publication = "doi:10.1016/j.atech.2026.102475",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Blessing Dzuda; Kora Simperegui",
		carob_date = "2026-08-17",
		carob_completion = 100,
		carob_effort = 5,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "Smart-Valleys%20dataset.xlsx"]
	r <- carobiner::read.excel(f)
	names(r) <- trimws(names(r))
	r$IV_code[r$ID == 182] <- "tgka08"

	# unreadable characters
	name <- gsub("\\?\\?[^A-Z]", "?", trimws(r$IV_Name))
	name[name %in% c("M'Bé", "M'bé")] <- "M'Bé"

	# the sites with more than one record for a year
	multi <- name %in% c("M'Bé", "Loka")

	d <- data.frame(
		trial_id = ifelse(multi, paste(name, r$Year, sep="_"), r$IV_code),
		field_id = r$IV_code,
		country = gsub("Cote d'Ivoire", "Côte d'Ivoire", r$Country),
		location = ifelse(multi, name, carobiner::fix_name(name, "title")),
		longitude = r$Longitude,
		latitude = r$Latitude,
		geo_from_source = TRUE,
		geo_source = NA,
		planting_date = as.character(r$Year),
		crop = "rice",
		valley_development = "Smart-Valleys",
		variety_type = tolower(r$Variety),
		planting_method = c(directseeding="direct seeding", transplanting="transplanting", broadcastseeding="broadcasting")[tolower(trimws(r$Seedtype))],
		N_fertilizer = r$`N fertilizer rate`,
		# from P2O5 and K2O, see notes
		P_fertilizer = r$`P fertilizer rate` / 2.29,
		K_fertilizer = r$`K fertilizer rate` / 1.2051,
		N_splits = as.integer(r$NsplitFertilizer),
		fertilizer_used = r$`N fertilizer rate` > 0,
		OM_used = r$`Organic amendment`,
		weeding_done = r$Weeding,
		herbicide_used = r$Herbicides != "None",
		herbicide_type = c(None="none", Both="selective;total", Herbicidetotal="total", Herbicideselected="selective")[r$Herbicides],
		insecticide_used = r$Insect_control,
		disease_control = r$Disease_control,
		irrigated = FALSE,
		# t/ha to kg/ha
		yield = r$`Yield Smart-Valleys` * 1000,
		yield_part = "grain",
		yield_moisture = as.numeric(NA),
		yield_isfresh = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	# yield in the adjacent valleys that were not developed
	v <- c("trial_id", "country", "location", "longitude", "latitude", "geo_from_source", "geo_source", "planting_date", "crop", "irrigated", "yield_part", "yield_moisture", "yield_isfresh", "on_farm", "is_survey")
	d2 <- d[, v]
	d2$valley_development <- "none"
	d2$yield <- r$`Yield_non developed IV` * 1000
	# computed, not observed
	d2 <- d2[abs(r$`Yield_non developed IV` / r$`Yield Smart-Valleys` - 0.5567) > 0.00005, ]
	# one record for each trial, with the most common value, see notes
	d2$yield <- ave(d2$yield, d2$trial_id, FUN=\(i) as.numeric(names(which.max(table(i)))))
	d2 <- unique(d2)

	d <- carobiner::bindr(d, d2)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
